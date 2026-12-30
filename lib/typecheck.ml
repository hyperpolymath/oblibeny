(* SPDX-License-Identifier: MPL-2.0 *)
(* Copyright (c) 2026 Jonathan D.A. Jewell *)

(** Type Checker for Oblíbený Constrained Form

    Performs type inference and checking for the constrained form.
    Ensures type correctness of expressions, statements, and function calls.
*)

open Ast
open Errors

module Env = Map.Make(String)

(** A variable binding.  [id] is unique per binding, so the echo discipline can
    tell a binding from another one that shadows it. *)
type binding = {
  typ: typ;
  is_mutable: bool;
  id: int;
}

(** The fields leading from a value to an echo inside it, outermost first; [[]]
    is the value itself *)
type path = string list

type type_env = {
  vars: binding Env.t;
  functions: (typ list * typ) Env.t;  (* (param types, return type) *)
  structs: (string * typ) list Env.t; (* struct name -> fields *)
  echo_fields: string Env.t;          (* struct name -> a field leading to an echo *)
  return_type: typ;                   (* of the function being checked *)
}

let empty_env = {
  vars = Env.empty;
  functions = Env.empty;
  structs = Env.empty;
  echo_fields = Env.empty;
  return_type = TPrim TUnit;
}

(** Type error exception *)
exception TypeError of string * Location.t

(** Check if two types are equal *)
let rec types_equal t1 t2 =
  match t1, t2 with
  | TPrim p1, TPrim p2 -> p1 = p2
  | TArray (t1', n1), TArray (t2', n2) -> types_equal t1' t2' && n1 = n2
  | TRef t1', TRef t2' -> types_equal t1' t2'
  | TFun (args1, ret1), TFun (args2, ret2) ->
    List.length args1 = List.length args2 &&
    List.for_all2 types_equal args1 args2 &&
    types_equal ret1 ret2
  | TStruct s1, TStruct s2 -> s1 = s2
  | TTrace, TTrace -> true
  | TEcho (a1, b1), TEcho (a2, b2) -> types_equal a1 a2 && types_equal b1 b2
  | _, _ -> false

(** Format type for error messages *)
let rec format_type = function
  | TPrim TI32 -> "i32"
  | TPrim TI64 -> "i64"
  | TPrim TU32 -> "u32"
  | TPrim TU64 -> "u64"
  | TPrim TBool -> "bool"
  | TPrim TUnit -> "()"
  | TArray (t, None) -> Printf.sprintf "[%s]" (format_type t)
  | TArray (t, Some n) -> Printf.sprintf "[%s; %d]" (format_type t) n
  | TRef t -> Printf.sprintf "&mut %s" (format_type t)
  | TFun (args, ret) ->
    Printf.sprintf "fn(%s) -> %s"
      (String.concat ", " (List.map format_type args))
      (format_type ret)
  | TStruct name -> name
  | TTrace -> "Trace"
  | TEcho (a, b) -> Printf.sprintf "echo[%s, %s]" (format_type a) (format_type b)

(** ==========================================================================
    AFFINE ECHO DISCIPLINE

    An echo is the residue of a non-injective collapse.  The discipline is
    content-sensitive:

        echo[A, B] is affine  iff  A or B is non-copyable.

    So echo[i64, i64] is unrestricted (project it freely), while echo[Cargo, i64],
    echo[i64, Cargo] and echo[array[i64], i64] are affine.  Echo never makes
    copyable data non-copyable by magic; it preserves the copyability discipline
    of its contents.

    For non-copyable contents, affine consumption is essential: otherwise
    echo[A, B] degenerates into an ordinary product A * B you can freely read from
    both sides, an unrestricted way to duplicate or inspect non-copyable residue.
    A non-copyable echo may be referenced at most once -- each reference, in
    particular each [echo_visible] / [echo_witness] projection, consumes it.

    A *copyable* echo (both components copyable, e.g. echo[i64, i64]) is
    unrestricted, mirroring how copyable values may be duplicated freely: if both
    sides are copyable, duplicating the echo smuggles in no extra authority, heap
    state, trace state, or hidden capability -- it is a bounded pair of copyable
    observations, and the "no rhino" boundary stays intact.

    This discipline applies to echo bindings and to echoes held in struct
    fields; everything else keeps its existing unrestricted usage.
    ========================================================================== *)

(** A type is copyable when it can be duplicated without affine cost. *)
let rec is_copyable = function
  | TPrim _ -> true
  | TEcho (a, b) -> is_copyable a && is_copyable b
  | TArray _ | TStruct _ | TRef _ | TFun _ | TTrace -> false

let is_affine_echo t = match t with
  | TEcho _ -> not (is_copyable t)
  | _ -> false

(** A type whose values the evaluator can decide equality on.  Equality is
    restricted to scalar primitives (integers and booleans): these are exactly
    the cases [Eval.eval_binop] handles for [Eq]/[Neq].  Compound types --
    echoes, arrays, structs, refs, traces, functions, and unit -- are NOT
    comparable.  Excluding echo also keeps it inside the constrained-form
    "no rhino" boundary: a residue may only be observed through
    [echo_visible]/[echo_witness], never structurally compared.  Without this
    restriction a program like [echo(1,2) == echo(3,4)] would type-check yet
    get stuck at runtime -- a type-safety (progress) hole. *)
let is_comparable = function
  | TPrim TBool -> true
  | TPrim (TI32 | TI64 | TU32 | TU64) -> true
  | TPrim TUnit -> false
  | TArray _ | TRef _ | TFun _ | TStruct _ | TTrace | TEcho _ -> false


(* ==========================================================================
   OVERWRITE / DROP DISCIPLINE (non-copyable echoes are linear: exactly once)

   The affine rule above forbids using a non-copyable echo *twice*.  This
   complements it with the other half: a non-copyable echo must be consumed
   *at least* once before it is discarded -- whether by reassignment
   (overwrite) or by going out of scope (drop).  Together they make a
   non-copyable echo linear: its retained residue cannot be silently thrown
   away, which is the type-level form of "an irreversible step must yield an
   echo of what it loses".  Copyable echoes (e.g. echo[i64,i64]) are exempt,
   as are reversible primitives (incr/decr/swap/^=), which lose nothing.

   A struct can hold echoes in its fields, so a binding has one residue for
   each echo reachable through them: for [b : Outer] that may be [b.x] and
   [b.inner.e].  Each residue in scope is in one of two states:


     live   bound, residue not yet consumed
     used   consumed; reading it again would duplicate the residue

   States are keyed by [binding.id], not by name, so a shadowing binding never
   changes the state of the one it hides.  A residue still live when control
   leaves the function has been lost, which is an error.

   A few struct declarations can describe a value holding exponentially many
   echoes, so they are never listed.  A value starts with one state for all of
   them, which is split by field only where the program names a field.
   ========================================================================== *)

module Ids = Map.Make(Int)

(** After alternative paths join, an echo can be both live and used *)
type echo_state = {
  live: Location.t option;  (* where bound *)
  used: Location.t option;  (* where used *)
}

(** The states of the echoes inside one value *)
type echo_tree =
  | Same of echo_state          (* every echo in it has this state *)
  | Split of echo_tree Env.t    (* by field; fields without an echo are absent *)

type residue = {
  owner: string;                (* name of the binding *)
  owner_type: typ;
  tree: echo_tree;
}

(** Whether a value of type [t] holds a non-copyable echo *)
let rec holds_echo env t =
  match t with
  | TEcho _ -> is_affine_echo t
  | TArray (elem, _) -> holds_echo env elem
  | TStruct name -> Env.mem name env.echo_fields
  | _ -> false

let struct_fields env = function
  | TStruct name -> Option.value (Env.find_opt name env.structs) ~default:[]
  | _ -> []

(** Find the structs that hold an echo, working outwards from those with one
    directly in a field.  Each struct is entered once, with a field whose own
    struct was entered before it, so following [echo_fields] always ends. *)
let find_echo_fields env =
  let rec element = function TArray (elem, _) -> element elem | t -> t in
  let containers = Env.fold (fun name fields acc ->
    List.fold_left (fun acc (field, t) ->
      match element t with
      | TStruct inner ->
        Env.update inner (fun l -> Some ((name, field) :: Option.value l ~default:[])) acc
      | _ -> acc) acc fields) env.structs Env.empty in
  let rec visit found = function
    | [] -> found
    | (name, _) :: rest when Env.mem name found -> visit found rest
    | (name, field) :: rest ->
      let outer = Option.value (Env.find_opt name containers) ~default:[] in
      visit (Env.add name field found) (List.rev_append outer rest)
  in
  let direct = Env.fold (fun name fields acc ->
    match List.find_opt (fun (_, t) -> is_affine_echo (element t)) fields with
    | Some (field, _) -> (name, field) :: acc
    | None -> acc) env.structs [] in
  { env with echo_fields = visit Env.empty direct }

(** The path to one of the echoes inside a value of type [t], for messages *)
let rec an_echo_in env t =
  match t with
  | TStruct name ->
    (match Env.find_opt name env.echo_fields with
     | Some field ->
       let inner = List.assoc_opt field (struct_fields env t) in
       field :: Option.fold ~none:[] ~some:(an_echo_in env) inner
     | None -> [])
  | _ -> []

(** The states of the echoes in a value of type [t], by field *)
let by_field env t = function
  | Split fields -> fields
  | Same _ as state ->
    List.fold_left (fun acc (field, field_t) ->
      if holds_echo env field_t then Env.add field state acc else acc
    ) Env.empty (struct_fields env t)

(** The path to an echo for which [test] gives a result, with that result *)
let rec find_echo env test t = function
  | Same state -> Option.map (fun x -> (an_echo_in env t, x)) (test state)
  | Split fields ->
    Seq.find_map (fun (field, sub) ->
      Option.bind (List.assoc_opt field (struct_fields env t)) (fun field_t ->
        Option.map (fun (path, x) -> (field :: path, x))
          (find_echo env test field_t sub))
    ) (Env.to_seq fields)

let live state = state.live
let used state = state.used

let format_path name path = String.concat "." (name :: path)

let echoes : residue Ids.t ref = ref Ids.empty

let live_bind env name b loc =
  if holds_echo env b.typ then
    echoes := Ids.add b.id
      { owner = name; owner_type = b.typ; tree = Same { live = Some loc; used = None } }
      !echoes

(** Join two alternative paths.  An echo consumed on one path only is both live
    and used afterwards, so neither using nor dropping it is accepted. *)
let join_echoes env r1 r2 =
  let first a b = if Option.is_some a then a else b in
  let rec join t tree1 tree2 =
    match tree1, tree2 with
    | Same s1, Same s2 ->
      Same { live = first s1.live s2.live; used = first s1.used s2.used }
    | _ ->
      let fields = struct_fields env t in
      Split (Env.union (fun field sub1 sub2 ->
        Option.map (fun field_t -> join field_t sub1 sub2) (List.assoc_opt field fields)
      ) (by_field env t tree1) (by_field env t tree2))
  in
  Ids.union (fun _ a b -> Some { a with tree = join a.owner_type a.tree b.tree }) r1 r2

(** The type of field [field] of a value of type [t] *)
let field_type env t field loc =
  match t with
  | TStruct name ->
    (match Env.find_opt name env.structs with
     | Some fields ->
       (match List.assoc_opt field fields with
        | Some field_t -> field_t
        | None ->
          raise (TypeError (
            Printf.sprintf "struct %s has no field %s" name field, loc)))
     | None ->
       raise (TypeError (Printf.sprintf "undefined struct: %s" name, loc)))
  | _ ->
    raise (TypeError (
      Printf.sprintf "field access requires struct type, got %s" (format_type t),
      loc))

(** Record a use of the value of type [t] at [path] inside [name]; raise if a
    non-copyable echo in it is used twice.  A first use also consumes the live
    residue. *)
let affine_use env name b path t loc =
  let use tree =
    match find_echo env used t tree with
    | Some (inner, _) ->
      let echo_t = List.fold_left (fun t field -> field_type env t field loc) t inner in
      raise (TypeError (
        Printf.sprintf
          "echo value '%s' is affine and was already used; a non-copyable echo \
           (%s) may be projected/used at most once"
          (format_path name (path @ inner)) (format_type echo_t),
        loc))
    | None -> Same { live = None; used = Some loc }
  in
  let rec use_at t tree = function
    | [] -> use tree
    | field :: rest ->
      let use_field sub = use_at (field_type env t field loc) sub rest in
      Split (Env.update field (Option.map use_field) (by_field env t tree))
  in
  if holds_echo env t then
    echoes := Ids.update b.id
      (Option.map (fun r -> { r with tree = use_at b.typ r.tree path })) !echoes

(** Drop discipline: no residue may be live when control leaves the function. *)
let check_nothing_dropped env =
  Ids.iter (fun _ r ->
    match find_echo env live r.owner_type r.tree with
    | None -> ()
    | Some (path, loc) ->
      raise (TypeError (
        Printf.sprintf
          "non-copyable echo '%s' goes out of scope with its residue never \
           consumed; project it (echo_visible/echo_witness) before it is \
           dropped" (format_path r.owner path),
        loc))
  ) !echoes

(** Each iteration of a loop must leave every echo bound outside it in the state
    it found it. *)
let check_loop_keeps_echoes env before loc =
  let rec check name t path tree1 tree2 =
    match tree1, tree2 with
    | Same s1, Same s2 ->
      let name () = format_path name (List.rev_append path (an_echo_in env t)) in
      (match s1.used, s2.used with
       | None, Some use_loc ->
         raise (TypeError (
           Printf.sprintf
             "non-copyable echo '%s' is used inside a loop body; it would be \
              consumed on every iteration" (name ()),
           use_loc))
       | _ -> ());
      if Option.is_some s2.live && Option.is_none s1.live then
        raise (TypeError (
          Printf.sprintf
            "non-copyable echo '%s' is assigned inside a loop body without \
             being consumed there; the next iteration would discard it" (name ()),
          loc))
    | _ ->
      let fields = struct_fields env t and after = by_field env t tree2 in
      Env.iter (fun field sub1 ->
        match List.assoc_opt field fields, Env.find_opt field after with
        | Some field_t, Some sub2 -> check name field_t (field :: path) sub1 sub2
        | _ -> ()
      ) (by_field env t tree1)
  in
  Env.iter (fun name b ->
    match Ids.find_opt b.id before, Ids.find_opt b.id !echoes with
    | Some r1, Some r2 -> check name b.typ [] r1.tree r2.tree
    | _ -> ()
  ) env.vars

(** Raise unless every struct named in the type [t] is declared.  [what] says where
    the type is written, because [loc] is the nearest location the AST has. *)
let rec check_declared env what t loc =
  let check t = check_declared env what t loc in
  match t with
  | TPrim _ | TTrace -> ()
  | TArray (t, _) | TRef t -> check t
  | TFun (args, ret) -> List.iter check args; check ret
  | TEcho (a, b) -> check a; check b
  | TStruct name ->
    if not (Env.mem name env.structs) then
      raise (TypeError (Printf.sprintf "%s: undefined type: %s" what name, loc))

let next_id = ref 0

(** Bind [name] in [env], hiding any earlier binding of the same name *)
let bind env name typ ~is_mutable loc =
  incr next_id;
  let b = { typ; is_mutable; id = !next_id } in
  live_bind env name b loc;
  { env with vars = Env.add name b env.vars }

let find_var env name loc =
  match Env.find_opt name env.vars with
  | Some b -> b
  | None -> raise (TypeError (Printf.sprintf "undefined variable: %s" name, loc))

(** Look up a variable that is about to be modified *)
let find_mutable env name loc =
  let b = find_var env name loc in
  if not b.is_mutable then
    raise (TypeError (
      Printf.sprintf "cannot modify '%s': it is immutable (declare it with 'let mut')"
        name, loc));
  b

(** Whether control never reaches the end of these statements: something that is
    always evaluated returns.  A loop may run zero times, so a [return] inside
    one does not count. *)
let rec always_returns stmts = List.exists stmt_returns stmts

and stmt_returns stmt =
  match stmt.stmt_desc with
  | SReturn _ -> true
  | SIf (cond, then_stmts, else_stmts) ->
    expr_returns cond
    || (always_returns then_stmts && always_returns else_stmts)
  | SLet (_, _, e) | SLetMut (_, _, e) | SAssign (_, e) | SExpr e
  | SIncr (_, e) | SDecr (_, e) | SXorAssign (_, e) | SAssertInvariant (e, _) ->
    expr_returns e
  | STrace (_, args) -> List.exists expr_returns args
  | SForRange _ | SSwap _ | SCheckpoint _ -> false

and expr_returns expr =
  match expr.expr_desc with
  | ELiteral _ | EVar _ -> false
  | EUnop (_, e) | EField (e, _) | EEchoVisible e | EEchoWitness e -> expr_returns e
  | EBinop (_, e1, e2) | EIndex (e1, e2) | EEcho (e1, e2) ->
    expr_returns e1 || expr_returns e2
  | ECall (_, args) -> List.exists expr_returns args
  | EStruct (_, fields) -> List.exists (fun (_, e) -> expr_returns e) fields
  | EIf (cond, then_e, else_e) ->
    expr_returns cond || (expr_returns then_e && expr_returns else_e)
  | EBlock (stmts, value) ->
    always_returns stmts || Option.fold ~none:false ~some:expr_returns value

(** Whether an expression reads or writes [name], in any scope *)
let rec mentions name expr =
  match expr.expr_desc with
  | ELiteral _ -> false
  | EVar x -> x = name
  | EUnop (_, e) | EField (e, _) | EEchoVisible e | EEchoWitness e -> mentions name e
  | EBinop (_, e1, e2) | EIndex (e1, e2) | EEcho (e1, e2) ->
    mentions name e1 || mentions name e2
  | EIf (c, t, e) -> mentions name c || mentions name t || mentions name e
  | ECall (_, args) -> List.exists (mentions name) args
  | EStruct (_, fields) -> List.exists (fun (_, e) -> mentions name e) fields
  | EBlock (stmts, value) ->
    List.exists (stmt_mentions name) stmts
    || Option.fold ~none:false ~some:(mentions name) value

and stmt_mentions name stmt =
  match stmt.stmt_desc with
  | SLet (_, _, e) | SLetMut (_, _, e) | SExpr e | SAssertInvariant (e, _) ->
    mentions name e
  | SAssign (x, e) | SIncr (x, e) | SDecr (x, e) | SXorAssign (x, e) ->
    x = name || mentions name e
  | SSwap (a, b) -> a = name || b = name
  | SIf (c, t, e) ->
    mentions name c || List.exists (stmt_mentions name) t
    || List.exists (stmt_mentions name) e
  | SForRange (_, _, _, body) -> List.exists (stmt_mentions name) body
  | SReturn e -> Option.fold ~none:false ~some:(mentions name) e
  | STrace (_, args) -> List.exists (mentions name) args
  | SCheckpoint _ -> false

(** The inverse of a reversible update evaluates the amount again, so it only
    undoes the update if the amount does not depend on the updated variable:
    [incr(x, x); decr(x, x)] would leave 0, not [x]. *)
let check_reversible_amount name amount loc =
  if mentions name amount then
    raise (TypeError (
      Printf.sprintf
        "the amount of a reversible update of '%s' cannot mention '%s'; \
         the update could not be reversed" name name,
      loc))

(** Check two alternatives from the same entry state and join the results.  A
    path that returned contributes nothing to what follows. *)
let check_alternatives env (check1, returns1) (check2, returns2) =
  let entry = !echoes in
  let r1 = check1 () in
  let after1 = !echoes in
  echoes := entry;
  let r2 = check2 () in
  if returns2 then echoes := after1
  else if not returns1 then echoes := join_echoes env after1 !echoes;
  (r1, r2)

(** [Some (x, path)] if the expression is the variable [x] or a field of it *)
let rec place expr =
  match expr.expr_desc with
  | EVar x -> Some (x, [])
  | EField (e, field) ->
    Option.map (fun (x, path) -> (x, path @ [field])) (place e)
  | _ -> None

(** Infer the type of an expression *)
let rec infer_expr env expr =
  match expr.expr_desc with
  | ELiteral (LInt _) -> TPrim TI64  (* Default integer type *)
  | ELiteral (LBool _) -> TPrim TBool
  | ELiteral LUnit -> TPrim TUnit

  | EVar name ->
    let b = find_var env name expr.expr_loc in
    affine_use env name b [] b.typ expr.expr_loc;
    b.typ

  | EBinop (op, e1, e2) ->
    let t1 = infer_expr env e1 in
    let t2 = infer_expr env e2 in
    (match op with
     | Add | Sub | Mul | Div | Mod ->
       if not (types_equal t1 (TPrim TI64) && types_equal t2 (TPrim TI64)) then
         raise (TypeError (
           Printf.sprintf "arithmetic operation requires i64, got %s and %s"
             (format_type t1) (format_type t2),
           expr.expr_loc));
       TPrim TI64
     | Eq | Neq ->
       if not (types_equal t1 t2) then
         raise (TypeError (
           Printf.sprintf "comparison requires same types, got %s and %s"
             (format_type t1) (format_type t2),
           expr.expr_loc));
       if not (is_comparable t1) then
         raise (TypeError (
           Printf.sprintf
             "equality is only defined on integer and boolean values, not %s; \
              project an echo with echo_visible/echo_witness before comparing"
             (format_type t1),
           expr.expr_loc));
       TPrim TBool
     | Lt | Le | Gt | Ge ->
       if not (types_equal t1 (TPrim TI64) && types_equal t2 (TPrim TI64)) then
         raise (TypeError (
           Printf.sprintf "comparison requires i64, got %s and %s"
             (format_type t1) (format_type t2),
           expr.expr_loc));
       TPrim TBool
     | And | Or ->
       if not (types_equal t1 (TPrim TBool) && types_equal t2 (TPrim TBool)) then
         raise (TypeError (
           Printf.sprintf "logical operation requires bool, got %s and %s"
             (format_type t1) (format_type t2),
           expr.expr_loc));
       TPrim TBool
     | BitAnd | BitOr | BitXor ->
       if not (types_equal t1 (TPrim TI64) && types_equal t2 (TPrim TI64)) then
         raise (TypeError (
           Printf.sprintf "bitwise operation requires i64, got %s and %s"
             (format_type t1) (format_type t2),
           expr.expr_loc));
       TPrim TI64)

  | EUnop (op, e) ->
    let t = infer_expr env e in
    (match op with
     | Neg ->
       if not (types_equal t (TPrim TI64)) then
         raise (TypeError (
           Printf.sprintf "negation requires i64, got %s" (format_type t),
           expr.expr_loc));
       TPrim TI64
     | Not ->
       if not (types_equal t (TPrim TBool)) then
         raise (TypeError (
           Printf.sprintf "logical not requires bool, got %s" (format_type t),
           expr.expr_loc));
       TPrim TBool
     | BitNot ->
       if not (types_equal t (TPrim TI64)) then
         raise (TypeError (
           Printf.sprintf "bitwise not requires i64, got %s" (format_type t),
           expr.expr_loc));
       TPrim TI64)

  | ECall (name, args) ->
    (match Env.find_opt name env.functions with
     | Some (param_types, ret_type) ->
       let arg_types = infer_operands env args in
       if List.length arg_types <> List.length param_types then
         raise (TypeError (
           Printf.sprintf "function %s expects %d arguments, got %d"
             name (List.length param_types) (List.length arg_types),
           expr.expr_loc));
       List.iter2 (fun expected actual ->
         if not (types_equal expected actual) then
           raise (TypeError (
             Printf.sprintf "type mismatch: expected %s, got %s"
               (format_type expected) (format_type actual),
             expr.expr_loc))
       ) param_types arg_types;
       ret_type
     | None ->
       raise (TypeError (Printf.sprintf "undefined function: %s" name, expr.expr_loc)))

  | EIf (cond, then_e, else_e) ->
    let cond_t = infer_expr env cond in
    if not (types_equal cond_t (TPrim TBool)) then
      raise (TypeError (
        Printf.sprintf "if condition must be bool, got %s" (format_type cond_t),
        expr.expr_loc));
    let (then_t, else_t) = check_alternatives env
      ((fun () -> infer_expr env then_e), expr_returns then_e)
      ((fun () -> infer_expr env else_e), expr_returns else_e) in
    if not (types_equal then_t else_t) then
      raise (TypeError (
        Printf.sprintf "if branches must have same type: %s vs %s"
          (format_type then_t) (format_type else_t),
        expr.expr_loc));
    then_t

  | EBlock (stmts, final) ->
    let env' = check_stmts env stmts in
    (match final with
     | Some e -> infer_expr env' e
     | None -> TPrim TUnit)

  | EIndex (arr, idx) ->
    let arr_t = infer_expr env arr in
    let idx_t = infer_expr env idx in
    if not (types_equal idx_t (TPrim TI64)) then
      raise (TypeError (
        Printf.sprintf "array index must be i64, got %s" (format_type idx_t),
        expr.expr_loc));
    (match arr_t with
     | TArray (elem_t, _) ->
       if holds_echo env elem_t then
         raise (TypeError (
           "an element holding a non-copyable echo cannot be taken out of an \
            array: the echoes in the other elements would be lost",
           expr.expr_loc));
       elem_t
     | _ ->
       raise (TypeError (
         Printf.sprintf "index requires array type, got %s" (format_type arr_t),
         expr.expr_loc)))

  | EField (e, field) ->
    (match place expr with
     | Some (name, path) ->
       (* Reading a field of a variable uses only the echoes in that field. *)
       let b = find_var env name expr.expr_loc in
       let t = List.fold_left (fun t field ->
         field_type env t field expr.expr_loc) b.typ path in
       affine_use env name b path t expr.expr_loc;
       t
     | None ->
       (* The rest of a temporary is gone once one field has been read. *)
       let t = infer_expr env e in
       let field_t = field_type env t field expr.expr_loc in
       List.iter (fun (other, other_t) ->
         if other <> field && holds_echo env other_t then
           raise (TypeError (
             Printf.sprintf
               "reading only '%s' discards the non-copyable echo in '%s'; bind \
                the struct to a variable first" field
               (String.concat "." (other :: an_echo_in env other_t)),
             expr.expr_loc))
       ) (struct_fields env t);
       field_t)

  | EStruct (name, field_inits) ->
    (match Env.find_opt name env.structs with
     | Some expected_fields ->
       (* Check all required fields are provided *)
       let provided_names = List.map fst field_inits in
       List.iter (fun (expected_name, _) ->
         if not (List.mem expected_name provided_names) then
           raise (TypeError (
             Printf.sprintf "missing field %s in struct %s" expected_name name,
             expr.expr_loc))
       ) expected_fields;
       if List.length (List.sort_uniq compare provided_names) <> List.length provided_names then
         raise (TypeError (
           Printf.sprintf "a field of struct %s is given more than once" name,
           expr.expr_loc));
       (* Check types of provided fields *)
       List.iter2 (fun field_name actual_t ->
         let expected_t = match List.assoc_opt field_name expected_fields with
           | Some t -> t
           | None ->
             raise (TypeError (
               Printf.sprintf "struct %s has no field %s" name field_name,
               expr.expr_loc))
         in
         if not (types_equal expected_t actual_t) then
           raise (TypeError (
             Printf.sprintf "field %s: expected %s, got %s"
               field_name (format_type expected_t) (format_type actual_t),
             expr.expr_loc))
       ) provided_names (infer_operands env (List.map snd field_inits));
       TStruct name
     | None ->
       raise (TypeError (
         Printf.sprintf "undefined struct: %s" name,
         expr.expr_loc)))

  | EEcho (src, base) ->
    (* echo(source, base) : echo[A, B] where A = type of source, B = type of base.
       The residue retains the source witness alongside the surviving base value. *)
    (match infer_operands env [src; base] with
     | [a; b] -> TEcho (a, b)
     | _ -> assert false)

  | EEchoVisible e ->
    (* The visible projection recovers the surviving base value (lossy direction). *)
    (match infer_expr env e with
     | TEcho (a, b) -> check_projection env ~lost:a ~kept_by:"echo_witness" expr; b
     | t ->
       raise (TypeError (
         Printf.sprintf "echo_visible requires an echo type, got %s" (format_type t),
         expr.expr_loc)))

  | EEchoWitness e ->
    (* The witness projection recovers the retained proof-relevant source constraint. *)
    (match infer_expr env e with
     | TEcho (a, b) -> check_projection env ~lost:b ~kept_by:"echo_visible" expr; a
     | t ->
       raise (TypeError (
         Printf.sprintf "echo_witness requires an echo type, got %s" (format_type t),
         expr.expr_loc)))

(** A projection consumes the whole echo, so the side it does not return must
    not hold an echo that nobody has consumed. *)
and check_projection env ~lost ~kept_by expr =
  if holds_echo env lost then
    raise (TypeError (
      Printf.sprintf
        "this projection discards a value of type %s, which holds a \
         non-copyable echo that was never consumed; use %s instead"
        (format_type lost) kept_by,
      expr.expr_loc))

(** Infer operands from left to right.  An echo that was already evaluated is
    live until the last operand is, so a [return] in a later one would drop it. *)
and infer_operands env exprs =
  let held = ref [] in
  let types = List.map (fun e ->
    let t = infer_expr env e in
    incr next_id;
    let b = { typ = t; is_mutable = false; id = !next_id } in
    live_bind env "(unnamed)" b e.expr_loc;
    held := b.id :: !held;
    t) exprs in
  echoes := List.fold_left (fun m id -> Ids.remove id m) !echoes !held;
  types

(** Check statements and return updated environment *)
and check_stmts env stmts =
  List.fold_left check_stmt env stmts

and check_let env name type_ann init_expr ~is_mutable loc =
  Option.iter (fun t -> check_declared env ("let " ^ name) t loc) type_ann;
  let init_t = infer_expr env init_expr in
  let declared_t = Option.value type_ann ~default:init_t in
  if not (types_equal declared_t init_t) then
    raise (TypeError (
      Printf.sprintf "%s binding: expected %s, got %s"
        (if is_mutable then "let mut" else "let")
        (format_type declared_t) (format_type init_t),
      loc));
  bind env name declared_t ~is_mutable loc

and check_stmt env stmt =
  match stmt.stmt_desc with
  | SLet (name, type_ann, init_expr) ->
    check_let env name type_ann init_expr ~is_mutable:false stmt.stmt_loc

  | SLetMut (name, type_ann, init_expr) ->
    check_let env name type_ann init_expr ~is_mutable:true stmt.stmt_loc

  | SAssign (name, expr) ->
    let expr_t = infer_expr env expr in
    let b = find_mutable env name stmt.stmt_loc in
    if not (types_equal b.typ expr_t) then
      raise (TypeError (
        Printf.sprintf "assignment: expected %s, got %s"
          (format_type b.typ) (format_type expr_t),
        stmt.stmt_loc));
    (* Overwrite discipline: reassigning a still-live non-copyable echo would
       silently discard its residue.  It must be consumed first. *)
    let still_live r = Option.is_some (find_echo env live b.typ r.tree) in
    if Option.fold ~none:false ~some:still_live (Ids.find_opt b.id !echoes) then
      raise (TypeError (
        Printf.sprintf
          "reassigning '%s' would discard a non-copyable echo whose residue \
           was never consumed; project it (echo_visible/echo_witness) before \
           overwriting" name,
        stmt.stmt_loc));
    (* The assignment installs a fresh residue, consumable once more. *)
    live_bind env name b stmt.stmt_loc;
    env

  | SIf (cond, then_stmts, else_stmts) ->
    let cond_t = infer_expr env cond in
    if not (types_equal cond_t (TPrim TBool)) then
      raise (TypeError (
        Printf.sprintf "if condition must be bool, got %s" (format_type cond_t),
        stmt.stmt_loc));
    ignore (check_alternatives env
      ((fun () -> check_stmts env then_stmts), always_returns then_stmts)
      ((fun () -> check_stmts env else_stmts), always_returns else_stmts));
    env

  | SForRange (var, _, _, body_stmts) ->
    let before = !echoes in
    let body_env = bind env var (TPrim TI64) ~is_mutable:false stmt.stmt_loc in
    ignore (check_stmts body_env body_stmts);
    check_loop_keeps_echoes env before stmt.stmt_loc;
    env

  | SExpr e ->
    let t = infer_expr env e in
    if holds_echo env t then
      raise (TypeError (
        Printf.sprintf
          "this statement discards a non-copyable echo (%s) whose residue was \
           never consumed; project it with echo_visible/echo_witness"
          (format_type t),
        stmt.stmt_loc));
    env

  | SReturn e ->
    let t = match e with
      | Some e -> infer_expr env e
      | None -> TPrim TUnit
    in
    if not (types_equal t env.return_type) then
      raise (TypeError (
        Printf.sprintf "return: expected %s, got %s"
          (format_type env.return_type) (format_type t),
        stmt.stmt_loc));
    check_nothing_dropped env;
    env

  | SSwap (a, b) ->
    let ba = find_mutable env a stmt.stmt_loc in
    let bb = find_mutable env b stmt.stmt_loc in
    if not (types_equal ba.typ bb.typ) then
      raise (TypeError (
        Printf.sprintf "swap requires same types, got %s and %s"
          (format_type ba.typ) (format_type bb.typ),
        stmt.stmt_loc));
    (* The residues change places, so their states do too: otherwise a used
       echo could be read again through the other name. *)
    (match Ids.find_opt ba.id !echoes, Ids.find_opt bb.id !echoes with
     | Some ra, Some rb ->
       echoes := Ids.add ba.id { ra with tree = rb.tree }
           (Ids.add bb.id { rb with tree = ra.tree } !echoes)
     | _ -> ());
    env

  | SIncr (name, delta) | SDecr (name, delta) ->
    check_reversible_amount name delta stmt.stmt_loc;
    let delta_t = infer_expr env delta in
    let b = find_mutable env name stmt.stmt_loc in
    if not (types_equal b.typ (TPrim TI64)) then
      raise (TypeError (
        Printf.sprintf "incr/decr requires i64 variable, got %s" (format_type b.typ),
        stmt.stmt_loc));
    if not (types_equal delta_t (TPrim TI64)) then
      raise (TypeError (
        Printf.sprintf "incr/decr delta must be i64, got %s" (format_type delta_t),
        stmt.stmt_loc));
    env

  | SXorAssign (name, expr) ->
    check_reversible_amount name expr stmt.stmt_loc;
    let expr_t = infer_expr env expr in
    let b = find_mutable env name stmt.stmt_loc in
    if not (types_equal b.typ (TPrim TI64)) then
      raise (TypeError (
        Printf.sprintf "xor_assign requires i64 variable, got %s" (format_type b.typ),
        stmt.stmt_loc));
    if not (types_equal expr_t (TPrim TI64)) then
      raise (TypeError (
        Printf.sprintf "xor_assign value must be i64, got %s" (format_type expr_t),
        stmt.stmt_loc));
    env

  | STrace (_, args) ->
    ignore (infer_operands env args);
    env

  | SCheckpoint _ -> env

  | SAssertInvariant (cond, _) ->
    let cond_t = infer_expr env cond in
    if not (types_equal cond_t (TPrim TBool)) then
      raise (TypeError (
        Printf.sprintf "assert_invariant condition must be bool, got %s" (format_type cond_t),
        stmt.stmt_loc));
    env

(** A constant is built from literals, operators and earlier constants.  Calls
    and blocks are excluded: the recursion check does not look inside
    constants. *)
let rec check_const_expr expr =
  match expr.expr_desc with
  | ELiteral _ | EVar _ -> ()
  | EUnop (_, e) -> check_const_expr e
  | EBinop (_, e1, e2) -> check_const_expr e1; check_const_expr e2
  | _ ->
    raise (TypeError (
      "a constant may only use literals, operators and earlier constants",
      expr.expr_loc))

(** Type check a complete program *)
let typecheck_program program =
  let diags = create_diagnostics () in
  echoes := Ids.empty;

  try
    (* First pass: collect struct definitions *)
    let env = List.fold_left (fun env decl ->
      match decl.decl_desc with
      | DStruct { name; fields } ->
        { env with structs = Env.add name fields env.structs }
      | _ -> env
    ) empty_env program.declarations in
    let env = find_echo_fields env in

    (* Structs may refer to later ones, so types are checked once all are known.
       [check_let] does the same for annotations inside function bodies. *)
    List.iter (fun { decl_desc; decl_loc = loc } ->
      match decl_desc with
      | DFunction { name; params; return_type; _ } ->
        List.iter (fun (param, t) ->
          check_declared env (Printf.sprintf "parameter %s of function %s" param name) t loc
        ) params;
        check_declared env (Printf.sprintf "return type of function %s" name) return_type loc
      | DStruct { name; fields } ->
        List.iter (fun (field, t) ->
          check_declared env (Printf.sprintf "field %s of struct %s" field name) t loc
        ) fields
      | DConst { name; typ; _ } -> check_declared env ("const " ^ name) typ loc
    ) program.declarations;

    (* Second pass: collect function signatures *)
    let env = List.fold_left (fun env decl ->
      match decl.decl_desc with
      | DFunction { name; params; return_type; _ } ->
        if name = "main" && params <> [] then
          raise (TypeError ("main cannot take parameters", decl.decl_loc));
        let param_types = List.map snd params in
        { env with functions = Env.add name (param_types, return_type) env.functions }
      | _ -> env
    ) env program.declarations in

    (* Third pass: constants, in order, so each sees only earlier ones *)
    let env = List.fold_left (fun env decl ->
      match decl.decl_desc with
      | DConst { name; typ; value } ->
        check_const_expr value;
        let value_t = infer_expr env value in
        if not (types_equal typ value_t) then
          raise (TypeError (
            Printf.sprintf "const %s: expected %s, got %s"
              name (format_type typ) (format_type value_t),
            decl.decl_loc));
        bind env name typ ~is_mutable:false decl.decl_loc
      | _ -> env
    ) env program.declarations in

    (* Fourth pass: check function bodies *)
    List.iter (fun decl ->
      match decl.decl_desc with
      | DFunction { name; params; body; return_type } ->
        echoes := Ids.empty;
        let fn_env = List.fold_left (fun env (param_name, param_type) ->
          bind env param_name param_type ~is_mutable:true decl.decl_loc
        ) { env with return_type } params in
        ignore (check_stmts fn_env body);
        if not (always_returns body) then begin
          if not (types_equal return_type (TPrim TUnit)) then
            raise (TypeError (
              Printf.sprintf
                "function %s must return %s, but can reach its end without returning"
                name (format_type return_type),
              decl.decl_loc));
          check_nothing_dropped env
        end
      | _ -> ()
    ) program.declarations;

    if has_errors diags then Result.Error diags else Result.Ok ()

  with
  | TypeError (msg, loc) ->
    error ~kind:(Errors.TypeError msg) ~loc ~msg diags;
    Result.Error diags
