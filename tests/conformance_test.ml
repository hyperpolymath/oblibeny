(* SPDX-License-Identifier: MPL-2.0 *)
(* Copyright (c) 2026 Jonathan D.A. Jewell *)

(** Conformance Test Suite for Oblíbený

    These tests verify:
    1. Valid constrained form programs are accepted
    2. Programs with loops are rejected
    3. Programs with recursion are rejected
    4. Call graph cycles are detected
    5. Reversibility operations work correctly
    6. Accountability trace is produced
*)

open Oblibeny
open Ast

(** Helper to create a simple program with one function *)
let program_with_main body =
  { module_name = Some "test";
    declarations = [
      mk_decl Location.dummy (DFunction {
        name = "main";
        params = [];
        return_type = TPrim TUnit;
        body;
      })
    ] }

(** Helper to create a multi-function program *)
let program_with_functions fns =
  { module_name = Some "test";
    declarations = List.map (fun (name, params, body) ->
      mk_decl Location.dummy (DFunction {
        name;
        params = List.map (fun p -> (p, TPrim TI64)) params;
        return_type = TPrim TUnit;
        body;
      })
    ) fns }

(* ============================================================================
   TEST: Valid constrained form programs
   ============================================================================ *)

let test_valid_empty_main () =
  let prog = program_with_main [] in
  let violations = Constrained_check.validate_program prog in
  Alcotest.(check int) "no violations" 0 (List.length violations)

let test_valid_let_binding () =
  let prog = program_with_main [
    mk_stmt Location.dummy (SLet ("x", None, mk_expr Location.dummy (ELiteral (LInt 42L))));
  ] in
  let violations = Constrained_check.validate_program prog in
  Alcotest.(check int) "no violations" 0 (List.length violations)

let test_valid_for_range () =
  let prog = program_with_main [
    mk_stmt Location.dummy (SLetMut ("x", None, mk_expr Location.dummy (ELiteral (LInt 0L))));
    mk_stmt Location.dummy (SForRange ("i", 0L, 10L, [
      mk_stmt Location.dummy (SIncr ("x", mk_expr Location.dummy (ELiteral (LInt 1L))));
    ]));
  ] in
  let violations = Constrained_check.validate_program prog in
  Alcotest.(check int) "no violations" 0 (List.length violations)

let test_valid_non_recursive_call () =
  let prog = program_with_functions [
    ("helper", [], [
      mk_stmt Location.dummy (STrace ("called", []));
    ]);
    ("main", [], [
      mk_stmt Location.dummy (SExpr (mk_expr Location.dummy (ECall ("helper", []))));
    ]);
  ] in
  let violations = Constrained_check.validate_program prog in
  Alcotest.(check int) "no violations" 0 (List.length violations)

(* ============================================================================
   TEST: Direct recursion rejection
   ============================================================================ *)

let test_reject_direct_recursion () =
  let prog = program_with_functions [
    ("recursive_fn", [], [
      (* recursive_fn calls itself *)
      mk_stmt Location.dummy (SExpr (mk_expr Location.dummy (ECall ("recursive_fn", []))));
    ]);
    ("main", [], []);
  ] in
  let violations = Constrained_check.validate_program prog in
  Alcotest.(check bool) "has violations" true (List.length violations > 0);
  (* Check it's specifically a recursive call violation *)
  let is_recursive_violation = function
    | Ast.RecursiveCall _ -> true
    | _ -> false
  in
  Alcotest.(check bool) "is recursive call violation" true
    (List.exists is_recursive_violation violations)

(* ============================================================================
   TEST: Indirect recursion / call graph cycle rejection
   ============================================================================ *)

let test_reject_mutual_recursion () =
  let prog = program_with_functions [
    ("fn_a", [], [
      mk_stmt Location.dummy (SExpr (mk_expr Location.dummy (ECall ("fn_b", []))));
    ]);
    ("fn_b", [], [
      mk_stmt Location.dummy (SExpr (mk_expr Location.dummy (ECall ("fn_a", []))));
    ]);
    ("main", [], []);
  ] in
  let violations = Constrained_check.validate_program prog in
  Alcotest.(check bool) "has violations" true (List.length violations > 0);
  (* Should detect cycle in call graph *)
  let is_cycle_violation = function
    | Ast.CyclicCallGraph _ -> true
    | _ -> false
  in
  Alcotest.(check bool) "is cyclic call graph violation" true
    (List.exists is_cycle_violation violations)

let test_reject_three_way_cycle () =
  let prog = program_with_functions [
    ("fn_a", [], [
      mk_stmt Location.dummy (SExpr (mk_expr Location.dummy (ECall ("fn_b", []))));
    ]);
    ("fn_b", [], [
      mk_stmt Location.dummy (SExpr (mk_expr Location.dummy (ECall ("fn_c", []))));
    ]);
    ("fn_c", [], [
      mk_stmt Location.dummy (SExpr (mk_expr Location.dummy (ECall ("fn_a", []))));
    ]);
    ("main", [], []);
  ] in
  let violations = Constrained_check.validate_program prog in
  Alcotest.(check bool) "has cycle violations" true (List.length violations > 0)

(* ============================================================================
   TEST: Acyclic call graph is accepted
   ============================================================================ *)

let test_accept_acyclic_call_chain () =
  let prog = program_with_functions [
    ("leaf", [], [
      mk_stmt Location.dummy (STrace ("leaf", []));
    ]);
    ("middle", [], [
      mk_stmt Location.dummy (SExpr (mk_expr Location.dummy (ECall ("leaf", []))));
    ]);
    ("main", [], [
      mk_stmt Location.dummy (SExpr (mk_expr Location.dummy (ECall ("middle", []))));
    ]);
  ] in
  let violations = Constrained_check.validate_program prog in
  Alcotest.(check int) "no violations for acyclic graph" 0 (List.length violations)

(* ============================================================================
   TEST: Evaluation and trace
   ============================================================================ *)

let test_eval_produces_trace () =
  let prog = program_with_main [
    mk_stmt Location.dummy (SCheckpoint "test");
    mk_stmt Location.dummy (STrace ("hello", []));
  ] in
  let (_, trace) = Eval.eval_program prog in
  let entries = Trace.to_list trace in
  Alcotest.(check bool) "trace has entries" true (List.length entries > 0)

let test_eval_incr_decr_reversible () =
  let prog = program_with_main [
    mk_stmt Location.dummy (SLetMut ("x", None, mk_expr Location.dummy (ELiteral (LInt 10L))));
    mk_stmt Location.dummy (SIncr ("x", mk_expr Location.dummy (ELiteral (LInt 5L))));
    mk_stmt Location.dummy (SDecr ("x", mk_expr Location.dummy (ELiteral (LInt 5L))));
    (* x should be back to 10 *)
    mk_stmt Location.dummy (SAssertInvariant (
      mk_expr Location.dummy (EBinop (Eq,
        mk_expr Location.dummy (EVar "x"),
        mk_expr Location.dummy (ELiteral (LInt 10L)))),
      "x should be 10 after incr/decr"));
  ] in
  (* Should not raise *)
  let _ = Eval.eval_program prog in
  Alcotest.(check bool) "incr/decr reversible" true true

let test_eval_swap_reversible () =
  let prog = program_with_main [
    mk_stmt Location.dummy (SLetMut ("a", None, mk_expr Location.dummy (ELiteral (LInt 1L))));
    mk_stmt Location.dummy (SLetMut ("b", None, mk_expr Location.dummy (ELiteral (LInt 2L))));
    mk_stmt Location.dummy (SSwap ("a", "b"));
    mk_stmt Location.dummy (SSwap ("a", "b"));
    (* Should be back to original *)
    mk_stmt Location.dummy (SAssertInvariant (
      mk_expr Location.dummy (EBinop (Eq,
        mk_expr Location.dummy (EVar "a"),
        mk_expr Location.dummy (ELiteral (LInt 1L)))),
      "a should be 1 after double swap"));
  ] in
  let _ = Eval.eval_program prog in
  Alcotest.(check bool) "swap reversible" true true

let test_eval_xor_self_inverse () =
  let prog = program_with_main [
    mk_stmt Location.dummy (SLetMut ("x", None, mk_expr Location.dummy (ELiteral (LInt 42L))));
    mk_stmt Location.dummy (SXorAssign ("x", mk_expr Location.dummy (ELiteral (LInt 0xFFL))));
    mk_stmt Location.dummy (SXorAssign ("x", mk_expr Location.dummy (ELiteral (LInt 0xFFL))));
    (* x should be back to 42 *)
    mk_stmt Location.dummy (SAssertInvariant (
      mk_expr Location.dummy (EBinop (Eq,
        mk_expr Location.dummy (EVar "x"),
        mk_expr Location.dummy (ELiteral (LInt 42L)))),
      "x should be 42 after double xor"));
  ] in
  let _ = Eval.eval_program prog in
  Alcotest.(check bool) "xor self-inverse" true true

(* ============================================================================
   TEST: Echo types (structured, non-total loss)
   ============================================================================ *)

let parse_ok src =
  match Parse.parse_string src with
  | Ok p -> p
  | Error e -> Alcotest.failf "parse failed: %s" e

(* A non-injective collapse: parity erases the source, but the echo retains a
   witness on it.  Mirrors echo-types'  Echo f y := Σ (x : A), f x ≡ y. *)
let echo_program_src = {|
fn collapse(n: i64) -> echo[i64, i64] {
  return echo(n, n % 2);
}

fn main() -> () {
  let e: echo[i64, i64] = collapse(7);
  let v: i64 = echo_visible(e);
  let w: i64 = echo_witness(e);
  assert_invariant(v == 1, "visible parity retained");
  assert_invariant(w == 7, "source witness retained");
}
|}

let test_echo_typechecks () =
  let prog = parse_ok echo_program_src in
  match Typecheck.typecheck_program prog with
  | Ok () -> Alcotest.(check bool) "echo program typechecks" true true
  | Error _ -> Alcotest.fail "echo program should typecheck"

let test_echo_no_constraint_violations () =
  let prog = parse_ok echo_program_src in
  let violations = Constrained_check.validate_program prog in
  Alcotest.(check int) "echo program is valid constrained form" 0 (List.length violations)

let test_echo_evaluates () =
  let prog = parse_ok echo_program_src in
  (* Asserts inside main must all pass, so this must not raise. *)
  let _ = Eval.eval_program prog in
  Alcotest.(check bool) "echo program evaluates" true true

(* The defining property: a non-injective map loses information (equal visible
   projections) yet the echo retains enough to distinguish the sources. *)
let test_echo_non_injective () =
  let src = {|
fn collapse(n: i64) -> echo[i64, i64] {
  return echo(n, n % 2);
}

fn main() -> () {
  let a: echo[i64, i64] = collapse(7);
  let b: echo[i64, i64] = collapse(9);
  assert_invariant(echo_visible(a) == echo_visible(b), "same surviving observation");
  assert_invariant(echo_witness(a) != echo_witness(b), "distinct retained witnesses");
}
|} in
  let prog = parse_ok src in
  let _ = Eval.eval_program prog in
  Alcotest.(check bool) "distinct witnesses under equal visible" true true

let test_echo_visible_requires_echo () =
  let src = {|
fn main() -> () {
  let bad: i64 = echo_visible(5);
}
|} in
  let prog = parse_ok src in
  match Typecheck.typecheck_program prog with
  | Error _ -> Alcotest.(check bool) "echo_visible on non-echo is a type error" true true
  | Ok () -> Alcotest.fail "echo_visible on i64 should not typecheck"

(* Type safety ("no rhino" + progress): an echo must not be structurally
   compared with ==/!=.  The evaluator only decides equality on scalars, so
   allowing echo == echo would type-check yet get stuck at runtime.  Equality
   is therefore restricted to integers and booleans; a residue is observed only
   via echo_visible/echo_witness. *)
let test_echo_not_comparable () =
  let src = {|
fn main() -> () {
  let a: echo[i64, i64] = echo(1, 2);
  let b: echo[i64, i64] = echo(3, 4);
  assert_invariant(a == b, "echoes are not structurally comparable");
}
|} in
  let prog = parse_ok src in
  match Typecheck.typecheck_program prog with
  | Error _ -> Alcotest.(check bool) "echo == echo is a type error" true true
  | Ok () -> Alcotest.fail "echo == echo should not typecheck (no structural equality on residue)"

(* A non-copyable echo: its witness is a struct (conservatively non-copyable),
   so the echo is affine -- usable at most once. *)
let noncopyable_echo_prelude = {|
struct Cargo { mass: i64 }

fn ship(m: i64) -> echo[Cargo, i64] {
  return echo(Cargo { mass: m }, m % 2);
}
|}

(* Affine: copyable echoes (echo[i64, i64]) may be projected repeatedly. *)
let test_echo_copyable_unrestricted () =
  let src = {|
fn collapse(n: i64) -> echo[i64, i64] {
  return echo(n, n % 2);
}

fn main() -> () {
  let e: echo[i64, i64] = collapse(7);
  let v: i64 = echo_visible(e);
  let w: i64 = echo_witness(e);
  assert_invariant(v == 1, "copyable echo reused freely");
  assert_invariant(w == 7, "copyable echo reused freely");
}
|} in
  let prog = parse_ok src in
  match Typecheck.typecheck_program prog with
  | Ok () -> Alcotest.(check bool) "copyable echo is unrestricted" true true
  | Error _ -> Alcotest.fail "copyable echo should be freely usable"

(* Affine: a non-copyable echo may be projected once. *)
let test_echo_noncopyable_single_use_ok () =
  let src = noncopyable_echo_prelude ^ {|
fn main() -> () {
  let e: echo[Cargo, i64] = ship(7);
  let v: i64 = echo_visible(e);
  assert_invariant(v == 1, "single projection is fine");
}
|} in
  let prog = parse_ok src in
  match Typecheck.typecheck_program prog with
  | Ok () -> Alcotest.(check bool) "single use of non-copyable echo is allowed" true true
  | Error _ -> Alcotest.fail "single projection of a non-copyable echo should typecheck"

(* Affine: projecting a non-copyable echo twice is a type error. *)
let test_echo_noncopyable_double_use_rejected () =
  let src = noncopyable_echo_prelude ^ {|
fn main() -> () {
  let e: echo[Cargo, i64] = ship(7);
  let v: i64 = echo_visible(e);
  let w: Cargo = echo_witness(e);
}
|} in
  let prog = parse_ok src in
  match Typecheck.typecheck_program prog with
  | Error _ -> Alcotest.(check bool) "double use of non-copyable echo is rejected" true true
  | Ok () -> Alcotest.fail "non-copyable echo used twice should not typecheck"

(* Affine discipline is content-sensitive on *either* side: a copyable witness
   with a non-copyable visible (echo[i64, Cargo]) is still affine.  This pins the
   "A or B is non-copyable" half of the rule, not just the witness. *)
let test_echo_noncopyable_visible_is_affine () =
  let src = {|
struct Cargo { mass: i64 }

fn ship(m: i64) -> echo[i64, Cargo] {
  return echo(m, Cargo { mass: m % 2 });
}

fn main() -> () {
  let e: echo[i64, Cargo] = ship(7);
  let v: Cargo = echo_visible(e);
  let w: i64 = echo_witness(e);
}
|} in
  let prog = parse_ok src in
  match Typecheck.typecheck_program prog with
  | Error _ -> Alcotest.(check bool) "echo with non-copyable visible side is affine" true true
  | Ok () -> Alcotest.fail "echo[i64, Cargo] used twice should not typecheck"

(* Overwrite/drop discipline: a non-copyable echo is linear (exactly once).
   Dropping one without consuming its residue is a type error. *)
let test_echo_noncopyable_drop_rejected () =
  let src = noncopyable_echo_prelude ^ {|
fn main() -> () {
  let e: echo[Cargo, i64] = ship(7);
}
|} in
  let prog = parse_ok src in
  match Typecheck.typecheck_program prog with
  | Error _ -> Alcotest.(check bool) "dropping an unconsumed non-copyable echo is rejected" true true
  | Ok () -> Alcotest.fail "a non-copyable echo dropped without consuming its residue should not typecheck"

(* Overwriting a still-live non-copyable echo discards its residue: rejected. *)
let test_echo_noncopyable_overwrite_rejected () =
  let src = noncopyable_echo_prelude ^ {|
fn main() -> () {
  let mut e: echo[Cargo, i64] = ship(7);
  e = ship(9);
  let v: i64 = echo_visible(e);
}
|} in
  let prog = parse_ok src in
  match Typecheck.typecheck_program prog with
  | Error _ -> Alcotest.(check bool) "overwriting a live non-copyable echo is rejected" true true
  | Ok () -> Alcotest.fail "overwriting an unconsumed non-copyable echo should not typecheck"

(* ...but reassigning after the residue has been consumed is fine. *)
let test_echo_noncopyable_overwrite_after_consume_ok () =
  let src = noncopyable_echo_prelude ^ {|
fn main() -> () {
  let mut e: echo[Cargo, i64] = ship(7);
  let v: i64 = echo_visible(e);
  e = ship(9);
  let w: i64 = echo_visible(e);
}
|} in
  let prog = parse_ok src in
  match Typecheck.typecheck_program prog with
  | Ok () -> Alcotest.(check bool) "overwrite after consuming the residue is allowed" true true
  | Error _ -> Alcotest.fail "reassigning a consumed non-copyable echo should typecheck"

(* Safety ("no rhino"): an echo expression must not let a recursive call slip
   past the constrained-form checker. *)
let test_echo_does_not_bypass_recursion () =
  let src = {|
fn loops() -> echo[i64, i64] {
  return echo(loops(), 0);
}

fn main() -> () {
}
|} in
  let prog = parse_ok src in
  let violations = Constrained_check.validate_program prog in
  let is_recursive = function Ast.RecursiveCall _ -> true | _ -> false in
  Alcotest.(check bool) "recursion hidden inside an echo is still rejected" true
    (List.exists is_recursive violations)

(* Safety ("no rhino"): echo memory is bounded as witness + visible, not open-ended. *)
let test_echo_memory_bounded () =
  let prog = program_with_main [
    mk_stmt Location.dummy (SLet ("e",
      Some (TEcho (TPrim TI64, TPrim TI64)),
      mk_expr Location.dummy (EEcho (
        mk_expr Location.dummy (ELiteral (LInt 0L)),
        mk_expr Location.dummy (ELiteral (LInt 0L))))));
  ] in
  Alcotest.(check int) "echo[i64, i64] memory = witness + visible (8 + 8)"
    16 (Static_analyzer.estimate_memory prog)

(* ============================================================================
   TEST: Static resource bounds cover what the evaluator does
   ============================================================================ *)

(* Every loop body below starts with a checkpoint, so the number of checkpoint
   entries in the trace is the number of iterations that ran. *)
let iterations_run prog =
  let (_, trace) = Eval.eval_program prog in
  List.length (List.filter
    (fun (e : Trace.entry) -> e.operation = "checkpoint") (Trace.to_list trace))

let check_bound msg expected src =
  let prog = parse_ok src in
  let bound = Static_analyzer.max_iterations_program prog in
  Alcotest.(check int64) msg expected bound;
  Alcotest.(check bool) (msg ^ ": covers the run") true
    (Int64.compare (Int64.of_int (iterations_run prog)) bound <= 0)

let test_bound_counts_loops_in_callees () =
  check_bound "10 calls of a 10-iteration function" 110L {|
fn work() -> () {
  for i in 0..10 { checkpoint("inner"); }
}
fn main() -> () {
  for i in 0..10 { checkpoint("outer"); work(); }
}
|}

let test_bound_reversed_range_is_empty () =
  check_bound "a reversed range does not cancel a real loop" 5L {|
fn main() -> () {
  for i in 10..0 { checkpoint("never"); }
  for i in 0..5 { checkpoint("runs"); }
}
|}

let test_bound_saturates () =
  let prog = parse_ok {|
fn main() -> () {
  for i in 0..4294967296 {
    for j in 0..4294967296 { checkpoint("x"); }
  }
}
|} in
  Alcotest.(check int64) "an overflowing bound saturates" Int64.max_int
    (Static_analyzer.max_iterations_program prog)

let test_analyze_recursive_program_ends () =
  let prog = program_with_functions [
    ("loops", [], [
      mk_stmt Location.dummy (SExpr (mk_expr Location.dummy (ECall ("loops", []))));
    ]);
    ("main", [], []);
  ] in
  let result = Static_analyzer.analyze prog in
  Alcotest.(check bool) "recursion is rejected" false result.is_valid;
  Alcotest.(check int) "no static call depth" max_int result.max_call_depth;
  Alcotest.(check int64) "no static iteration bound" Int64.max_int
    result.max_loop_iterations

let test_for_range_counts_in_int64 () =
  (* 2^62 does not fit in an OCaml int. *)
  let prog = parse_ok {|
fn main() -> () {
  let mut seen: i64 = 0;
  for i in 4611686018427387904..4611686018427387905 { seen = i; }
  assert_invariant(seen == 4611686018427387904, "loop variable is exact");
}
|} in
  ignore (Eval.eval_program prog)

(* ============================================================================
   TEST: Type soundness -- what the checker accepts, the evaluator can run
   ============================================================================ *)

let accepts msg src =
  match Typecheck.typecheck_program (parse_ok src) with
  | Ok () -> ()
  | Error diags ->
    Alcotest.failf "%s: rejected: %s" msg
      (String.concat "; "
         (List.map (fun (d : Errors.diagnostic) -> d.message) diags.Errors.items))

let rejects msg src =
  match Typecheck.typecheck_program (parse_ok src) with
  | Ok () -> Alcotest.failf "%s: accepted" msg
  | Error _ -> ()

(* Accepted, and [main] returns this integer. *)
let returns msg expected src =
  accepts msg src;
  match Eval.eval_program (parse_ok src) with
  | (Eval.VInt n, _) -> Alcotest.(check int64) msg expected n
  | (v, _) -> Alcotest.failf "%s: got %s" msg (Eval.show_value v)

let test_return_types () =
  rejects "wrong return type" "fn f() -> i64 { return true; } fn main() -> () { }";
  rejects "bare return from a non-unit function"
    "fn f() -> i64 { return; } fn main() -> () { }";
  rejects "value returned from a unit function" "fn main() -> () { return 1; }";
  rejects "wrong type returned inside a nested block"
    "fn f() -> i64 { for i in 0..3 { if true { return false; } } return 1; } \
     fn main() -> () { }"

let test_missing_return () =
  rejects "no return at all" "fn f() -> i64 { } fn main() -> () { }";
  rejects "return on one branch only"
    "fn f(c: bool) -> i64 { if (c) { return 1; } } fn main() -> () { }";
  rejects "a loop may run zero times"
    "fn f() -> i64 { for i in 0..0 { return 1; } } fn main() -> () { }";
  returns "return on both branches" 3L
    "fn f(c: bool) -> i64 { if (c) { return 1; } else { return 2; } } \
     fn main() -> i64 { return f(true) + f(false); }";
  accepts "a unit function may fall off its end" "fn main() -> () { }";
  returns "return inside an initializer" 1L
    "fn main() -> i64 { let x = { return 1; }; }";
  returns "return inside a call argument" 1L
    "fn f(u: ()) -> () { } fn main() -> i64 { f({ return 1; }); }";
  returns "return inside a condition" 1L
    "fn f(u: ()) -> bool { return true; } \
     fn main() -> i64 { if (f({ return 1; })) { } }";
  rejects "a return in one branch of an initializer is not enough"
    "fn main() -> i64 { let x = { if true { return 1; } }; }"

let test_loop_variable () =
  returns "loop variable is readable" 10L
    "fn main() -> i64 { let mut s = 0; for i in 0..5 { s = s + i; } return s; }";
  rejects "loop variable is an i64"
    "fn main() -> () { for i in 0..5 { let b: bool = i; } }";
  rejects "loop variable is immutable"
    "fn main() -> () { for i in 0..5 { i = 9; } }";
  rejects "loop variable is gone after the loop"
    "fn main() -> i64 { for i in 0..5 { } return i; }"

let test_constants () =
  returns "constants reach main, callees and later constants" 21L
    "const A: i64 = 3; const B: i64 = A * 2 + 1; \
     fn f() -> i64 { return B; } fn main() -> i64 { return A * f(); }";
  returns "a local shadows a constant" 5L
    "const A: i64 = 3; fn main() -> i64 { let A = 5; return A; }";
  rejects "wrong type" "const A: i64 = true; fn main() -> () { }";
  rejects "later constant" "const A: i64 = B; const B: i64 = 1; fn main() -> () { }";
  rejects "call in a constant"
    "fn f() -> i64 { return 1; } const A: i64 = f(); fn main() -> () { }";
  rejects "block in a constant" "const A: () = { }; fn main() -> () { }";
  rejects "assignment to a constant"
    "const A: i64 = 1; fn main() -> () { A = 2; }"

let test_immutable_let () =
  let with_x decl use =
    Printf.sprintf "fn main() -> () { %s x: i64 = 1; let mut y: i64 = 2; %s }" decl use in
  List.iter (fun use ->
    rejects ("let: " ^ use) (with_x "let" use);
    accepts ("let mut: " ^ use) (with_x "let mut" use)
  ) [ "x = 2;"; "incr(x, 1);"; "decr(x, 1);"; "x ^= 3;"; "swap(x, y);"; "swap(y, x);" ];
  rejects "an immutable shadow hides a mutable binding"
    "fn main() -> () { let mut x = 1; let x = 2; x = 3; }";
  accepts "the outer mutable binding is back after the block"
    "fn main() -> () { let mut x = 1; if true { let x = 2; } x = 3; }"

let test_block_scope () =
  returns "a let in an if body does not leak" 2L
    "fn main() -> i64 { let x = 1; if true { let x = true; } return x + 1; }";
  returns "a let in a block expression does not leak" 2L
    "fn main() -> i64 { let x = 1; { let x = true; }; return x + 1; }";
  returns "a let in a loop body does not leak" 2L
    "fn main() -> i64 { let x = 1; for i in 0..3 { let x = true; } return x + 1; }";
  returns "a loop variable does not overwrite an outer one" 7L
    "fn main() -> i64 { let i = 7; for i in 0..3 { } return i; }";
  returns "assignment inside a block reaches the outer variable" 4L
    "fn main() -> i64 { let mut x = 1; if true { x = 4; let x = 9; } return x; }"

let test_struct_literals () =
  rejects "unknown field"
    "struct P { a: i64 } fn main() -> () { let p = P { a: 1, zz: 2 }; }";
  rejects "field given twice"
    "struct P { a: i64 } fn main() -> () { let p = P { a: 1, a: 2 }; }"

let test_main_has_no_parameters () =
  rejects "nothing supplies them" "fn main(n: i64) -> i64 { return n; }"

(* A non-copyable echo is consumed exactly once, on every path. *)
let cargo body =
  "struct Cargo { id: i64 } \
   fn sink(e: echo[Cargo, i64]) -> i64 { return echo_visible(e); } " ^ body

let test_echo_linear_swap () =
  rejects "swap does not refresh a used echo" (cargo
    "fn main() -> i64 { \
       let mut a = echo(Cargo { id: 1 }, 10); let mut b = echo(Cargo { id: 2 }, 20); \
       let x = echo_visible(a); swap(a, b); return x + echo_visible(b); }");
  returns "the unused echo is usable under its new name" 30L (cargo
    "fn main() -> i64 { \
       let mut a = echo(Cargo { id: 1 }, 10); let mut b = echo(Cargo { id: 2 }, 20); \
       let x = echo_visible(a); swap(a, b); return x + echo_visible(a); }")

let test_echo_linear_return () =
  rejects "early return drops a live echo" (cargo
    "fn main() -> i64 { let a = echo(Cargo { id: 1 }, 10); \
       if true { return 0; } return echo_visible(a); }");
  returns "each path consumes it once" 10L (cargo
    "fn main() -> i64 { let a = echo(Cargo { id: 1 }, 10); \
       if true { return echo_visible(a); } return sink(a); }");
  let two = "fn two(e: echo[Cargo, i64], u: ()) -> i64 { return echo_visible(e); } " in
  rejects "return while an unnamed echo waits to be passed" (cargo (two ^
    "fn main() -> i64 { return two(echo(Cargo { id: 1 }, 10), { return 0; }); }"));
  rejects "return while a consumed variable waits to be passed" (cargo (two ^
    "fn main() -> i64 { let a = echo(Cargo { id: 1 }, 10); \
       return two(a, { return 0; }); }"));
  returns "a later argument that does not return" 10L (cargo (two ^
    "fn main() -> i64 { return two(echo(Cargo { id: 1 }, 10), ()); }"))

let test_echo_linear_scopes () =
  rejects "shadowing a live echo" (cargo
    "fn main() -> i64 { let a = echo(Cargo { id: 1 }, 10); \
       let a = echo(Cargo { id: 2 }, 20); return echo_visible(a); }");
  returns "a new binding may reuse a consumed name" 30L (cargo
    "fn main() -> i64 { let a = echo(Cargo { id: 1 }, 10); let x = echo_visible(a); \
       let a = echo(Cargo { id: 2 }, 20); return x + echo_visible(a); }");
  rejects "an inner shadow does not refresh the outer echo" (cargo
    "fn main() -> i64 { let a = echo(Cargo { id: 1 }, 10); let x = echo_visible(a); \
       if true { let a = echo(Cargo { id: 2 }, 20); let y = echo_visible(a); } \
       return x + echo_visible(a); }");
  rejects "dropped by a parameter" (cargo
    "fn drop(e: echo[Cargo, i64]) -> () { } \
     fn main() -> () { drop(echo(Cargo { id: 1 }, 10)); }");
  rejects "dropped by an expression statement" (cargo
    "fn main() -> () { echo(Cargo { id: 1 }, 10); }");
  rejects "consumed on one path only" (cargo
    "fn main() -> i64 { let a = echo(Cargo { id: 1 }, 10); \
       if true { let x = echo_visible(a); } return 0; }")

let test_echo_linear_loops () =
  rejects "dropped by every iteration" (cargo
    "fn main() -> () { for i in 0..3 { let a = echo(Cargo { id: 1 }, 10); } }");
  rejects "overwritten by the next iteration" (cargo
    "fn main() -> i64 { let mut a = echo(Cargo { id: 1 }, 10); let x = echo_visible(a); \
       for i in 0..3 { a = echo(Cargo { id: 2 }, 20); } return echo_visible(a); }");
  returns "consumed then replaced in each iteration" 40L (cargo
    "fn main() -> i64 { let mut a = echo(Cargo { id: 1 }, 10); let mut s = 0; \
       for i in 0..3 { s = s + echo_visible(a); a = echo(Cargo { id: 2 }, 10); } \
       return s + echo_visible(a); }")

(* ============================================================================
   TEST: Parsing of conditions, blocks with a value, and else-if
   ============================================================================ *)

let main body = "fn main() -> i64 { " ^ body ^ " }"

let test_parse_condition_ends_at_brace () =
  returns "a variable" 1L (main "let c = true; if c { return 1; } return 2;");
  returns "a comparison ending in a variable" 1L
    (main "let a = 1; let b = 2; if a < b { return 1; } return 2;");
  returns "a parenthesised struct literal is still allowed" 1L
    ("struct P { a: i64 } " ^ main "if (P { a: 1 }).a == 1 { return 1; } return 2;")

let test_parse_block_value () =
  returns "final expression" 6L (main "let y = { let x = 5; x + 1 }; return y;");
  returns "if expression" 2L (main "let y = if false { 1 } else { 2 }; return y;");
  returns "statements before each value" 7L
    (main "let y = if true { let x = 6; x + 1 } else { let x = 2; x }; return y;");
  returns "an if ending a block is its value" 3L
    (main "let y = { if true { 3 } else { 4 } }; return y;");
  returns "a statement if ending a block is not" 9L
    (main "let mut z = 0; let u: () = { if true { z = 9; } }; return z;");
  returns "an if with a value inside a larger expression" 11L
    (main "return 10 + if true { 1 } else { 2 };");
  returns "the same as the value of a block" 11L
    (main "let y = { 10 + if true { 1 } else { 2 } }; return y;");
  returns "a block as a later operand" 15L
    (main "let y = { 3 * { let a = 5; a } }; return y;");
  returns "a larger expression as a statement" 4L
    (main "let x = 4; x + if true { 1 } else { 2 }; return x;")

let test_parse_else_if () =
  let pick n = Printf.sprintf
    "fn f(n: i64) -> i64 { if n == 0 { return 10; } else if n == 1 { return 11; } \
     else { return 12; } } fn main() -> i64 { return f(%d); }" n in
  returns "first" 10L (pick 0);
  returns "second" 11L (pick 1);
  returns "last" 12L (pick 2);
  returns "without a final else" 5L
    (main "let mut x = 5; if false { x = 1; } else if false { x = 2; } return x;");
  returns "as an expression" 2L
    (main "let y = if false { 1 } else if true { 2 } else { 3 }; return y;")

let test_parse_consecutive_statements () =
  returns "an if does not swallow what follows" (-1L)
    (main "let mut x = 0; if true { x = 1; } -x; return -x;");
  returns "a block does not swallow what follows" 4L
    (main "let mut x = 3; { x = 4; } (x); return x;")

let test_parse_precedence () =
  returns "arithmetic" 7L (main "return 1 + 2 * 3;");
  returns "left associative" 5L (main "return 10 - 2 - 3;");
  returns "field access binds tightest" (-3L)
    ("struct P { a: i64 } " ^ main "let p = P { a: 4 }; return -p.a + 1;")

(* ============================================================================
   TEST: Reversible updates have the inverse the contracts promise (R2, R3)
   ============================================================================ *)

let test_update_amount_excludes_target () =
  let with_x stmt =
    main (Printf.sprintf "let mut x = 5; let y = 3; %s return x;" stmt) in
  List.iter (fun stmt -> rejects stmt (with_x stmt)) [
    "incr(x, x);"; "decr(x, x);"; "x ^= x;"; "incr(x, 2 * (y + x));";
    "incr(x, if x == 5 { 1 } else { 2 });"; "incr(x, { x = 1; 2 });" ];
  returns "incr then decr" 5L (with_x "incr(x, y * 2); decr(x, y * 2);");
  returns "xor twice" 5L (with_x "x ^= y + 1; x ^= y + 1;")

(* ============================================================================
   TEST: Errors point at the source
   ============================================================================ *)

let start_of (loc : Location.t) = (loc.loc_start.pos_line, loc.loc_start.pos_col)
let position = Alcotest.(pair int int)

let type_error_at msg expected src =
  match Typecheck.typecheck_program (parse_ok src) with
  | Ok () -> Alcotest.failf "%s: accepted" msg
  | Error { items = d :: _ } -> Alcotest.check position msg expected (start_of d.location)
  | Error { items = [] } -> Alcotest.failf "%s: no diagnostic" msg

let test_type_error_location () =
  type_error_at "expression" (3, 11) "fn main() -> () {\n  let x = 1;\n  let y = x + true;\n}";
  type_error_at "statement" (3, 3) "fn main() -> () {\n  let x = 1;\n  x = 2;\n}";
  type_error_at "a bad condition is reported at its if" (4, 8)
    "/* a\n b */ fn main() -> () { // c\n  if true { }\n  else if (1) { }\n}"

let test_syntax_error_location () =
  let error_at msg expected src =
    match Parse.parse_located src with
    | Ok _ -> Alcotest.failf "%s: parsed" msg
    | Error (_, loc) -> Alcotest.check position msg expected (start_of loc) in
  error_at "unexpected token" (2, 11) "fn main() -> () {\n  let x = ;\n}";
  error_at "unexpected end" (1, 18) "fn main() -> () {";
  error_at "unknown character" (2, 3) "fn main() -> () {\n  $\n}"

let test_recursion_location () =
  let prog = parse_ok "fn f() -> () {\n  let a = 1;\n  f();\n}\nfn main() -> () { }" in
  match List.find_map (function Ast.RecursiveCall { loc; _ } -> Some loc | _ -> None)
          (Constrained_check.validate_program prog) with
  | Some loc -> Alcotest.check position "the call" (3, 3) (start_of loc)
  | None -> Alcotest.fail "recursion not reported"

let test_lsp_range () =
  match Lsp_diagnostics.get_diagnostics "file:///t.obl"
          "fn main() -> () {\n  let x = 1 + true;\n}" with
  | [ d ] ->
    Alcotest.(check position) "start is 0-based" (1, 10)
      (d.range.start_pos.line, d.range.start_pos.character);
    Alcotest.(check position) "end is exclusive" (1, 18)
      (d.range.end_pos.line, d.range.end_pos.character)
  | ds -> Alcotest.failf "expected one diagnostic, got %d" (List.length ds)

let test_lsp_range_is_utf16 () =
  let start_and_end src =
    match Lsp_diagnostics.get_diagnostics "file:///t.obl" src with
    | [ d ] ->
      ((d.range.start_pos.line, d.range.start_pos.character),
       (d.range.end_pos.line, d.range.end_pos.character))
    | ds -> Alcotest.failf "expected one diagnostic, got %d" (List.length ds) in
  let check = Alcotest.(check (pair position position)) in
  check "ASCII" ((0, 32), (0, 33))
    (start_and_end "fn main() -> () { /*e*/ let x = ; }");
  check "two bytes, one unit" ((0, 32), (0, 33))
    (start_and_end "fn main() -> () { /*é*/ let x = ; }");
  check "four bytes, two units" ((1, 17), (1, 18))
    (start_and_end "/* é */ fn main() -> () {\n  /*😀*/ let x = ; }");
  check "type error" ((0, 32), (0, 40))
    (start_and_end "fn main() -> () { /*é*/ let x = 1 + true; }")

(* A non-copyable echo in a struct field follows the same rule, field by field. *)
let boxed body =
  cargo ("struct Box { e: echo[Cargo, i64], n: i64 } struct Outer { b: Box, m: i64 } \
          struct Pair { x: echo[Cargo, i64], y: echo[Cargo, i64] } \
          fn mk(v: i64) -> Box { return Box { e: echo(Cargo { id: 1 }, v), n: 5 }; } \
          fn take(b: Box) -> i64 { return echo_visible(b.e); } " ^ body)

let test_echo_field_used_once () =
  let main body = boxed (main body) in
  returns "ordinary fields stay readable before and after" 20L
    (main "let b = mk(10); let k = b.n; return k + echo_visible(b.e) + b.n;");
  returns "the whole struct may be passed on" 10L (main "let b = mk(10); return take(b);");
  returns "each field has its own state" 30L
    (main "let p = Pair { x: echo(Cargo { id: 1 }, 10), y: echo(Cargo { id: 2 }, 20) }; \
           return echo_visible(p.x) + echo_visible(p.y);");
  returns "nested field" 11L
    (main "let o = Outer { b: mk(10), m: 1 }; return echo_visible(o.b.e) + o.m;");
  rejects "field read twice"
    (main "let b = mk(10); return echo_visible(b.e) + echo_visible(b.e);");
  rejects "nested field read twice"
    (main "let o = Outer { b: mk(10), m: 1 }; \
           return echo_visible(o.b.e) + echo_visible(o.b.e);");
  rejects "read through a copy of the struct"
    (main "let b = mk(10); let c = b; return echo_visible(b.e) + echo_visible(c.e);");
  rejects "struct passed on after its field was read"
    (main "let b = mk(10); return echo_visible(b.e) + take(b);");
  rejects "field read after an inner struct was moved out"
    (main "let o = Outer { b: mk(10), m: 1 }; return take(o.b) + echo_visible(o.b.e);")

let test_echo_field_not_dropped () =
  rejects "never read" (boxed (main "let b = mk(10); return b.n;"));
  rejects "only one of two read" (boxed (main
    "let p = Pair { x: echo(Cargo { id: 1 }, 10), y: echo(Cargo { id: 2 }, 20) }; \
     return echo_visible(p.x);"));
  rejects "by a parameter" (boxed ("fn f(b: Box) -> i64 { return b.n; } " ^ main "return f(mk(10));"));
  rejects "by an expression statement" (boxed (main "mk(10); return 0;"));
  rejects "by overwriting"
    (boxed (main "let mut b = mk(10); b = mk(20); return echo_visible(b.e);"));
  returns "overwriting after consuming" 30L
    (boxed (main "let mut b = mk(10); let x = echo_visible(b.e); b = mk(20); \
                  return x + echo_visible(b.e);"));
  rejects "by reading another field of a temporary" (boxed (main "return mk(10).n;"));
  returns "reading the echo of a temporary" 10L
    (boxed (main "return echo_visible(mk(10).e);"));
  rejects "by an early return" (boxed (main
    "let b = mk(10); if true { return 0; } return echo_visible(b.e);"));
  rejects "by a return in a later operand" (boxed
    ("fn two(b: Box, u: ()) -> i64 { return take(b); } " ^ main "return two(mk(10), { return 0; });"))

let test_echo_field_swap_and_loops () =
  let main body = boxed (main body) in
  rejects "swap does not refresh a used field"
    (main "let mut a = mk(10); let mut b = mk(20); let x = echo_visible(a.e); \
           swap(a, b); return x + echo_visible(b.e);");
  returns "the unused field is usable under its new name" 30L
    (main "let mut a = mk(10); let mut b = mk(20); let x = echo_visible(a.e); \
           swap(a, b); return x + echo_visible(a.e);");
  rejects "read in a loop"
    (main "let b = mk(10); let mut s = 0; \
           for i in 0..3 { s = s + echo_visible(b.e); } return s;");
  rejects "overwritten by the next iteration"
    (main "let mut b = mk(10); let x = echo_visible(b.e); \
           for i in 0..3 { b = mk(20); } return echo_visible(b.e);");
  returns "ordinary field read in a loop" 25L
    (main "let b = mk(10); let mut s = 0; for i in 0..3 { s = s + b.n; } \
           return s + echo_visible(b.e);")

let test_echo_projection_keeps_residue () =
  rejects "visible side drops an echo in the witness"
    (boxed (main "return echo_visible(echo(echo(Cargo { id: 1 }, 10), 2));"));
  rejects "visible side drops a struct with an echo"
    (boxed (main "return echo_visible(echo(mk(10), 2));"));
  rejects "witness side drops an echo in the visible side"
    (boxed (main "return echo_witness(echo(2, echo(Cargo { id: 1 }, 10)));"));
  returns "projecting to the inner echo" 10L
    (boxed (main "return echo_visible(echo_witness(echo(echo(Cargo { id: 1 }, 10), 2)));"));
  returns "projecting to the struct" 10L
    (boxed (main "return take(echo_witness(echo(mk(10), 2)));"))

let test_echo_field_types () =
  returns "a struct without an echo may be reused (contract A2)" 4L
    ("struct S { n: i64 } fn f(s: S) -> i64 { return s.n; } "
     ^ main "let s = S { n: 1 }; let t = s; return f(s) + f(s) + s.n + t.n;");
  accepts "a struct without an echo may be dropped (contract A2)"
    ("struct S { n: i64 } " ^ main "let s = S { n: 1 }; return 0;");
  rejects "a struct still makes an echo non-copyable (contract A2)"
    ("struct S { n: i64 } " ^ main "let e = echo(S { n: 1 }, 1); \
                                    return echo_visible(e) + echo_visible(e);");
  accepts "a copyable echo in a field is unrestricted"
    "struct C { e: echo[i64, i64] } fn main() -> i64 { let c = C { e: echo(1, 2) }; \
     return echo_visible(c.e) + echo_witness(c.e); }";
  accepts "a struct type may mention itself"
    "struct L { next: L, n: i64 } fn f(l: L) -> i64 { return l.n; } fn main() -> () { }";
  rejects "a struct reached through one that mentions itself still holds its echo"
    (cargo "struct A { b: B, e: echo[Cargo, i64] } struct B { a: A } \
            fn f(b: B) -> () { } fn main() -> () { }")

(* Contract A3.  There are no array literals yet, so arrays are parameters here
   and the programs are only checked. *)
let test_echo_and_arrays () =
  let f signature body =
    boxed (Printf.sprintf "fn f(%s { %s } fn main() -> () { }" signature body) in
  accepts "an array without an echo may be reused"
    (f "a: [i64; 2]) -> i64"
       "let b = a; let mut s = a[0] + b[1]; for i in 0..2 { s = s + a[i]; } return s;");
  accepts "an array without an echo may be dropped" (f "a: [i64; 2]) -> i64" "return 0;");
  accepts "an array of copyable echoes may be reused"
    (f "a: [echo[i64, i64]; 2]) -> i64" "return echo_visible(a[0]) + echo_visible(a[0]);");
  accepts "an echo of an array, used once"
    (f "e: echo[[i64; 2], i64]) -> i64" "return echo_visible(e);");
  rejects "an array as witness makes an echo non-copyable"
    (f "e: echo[[i64; 2], i64]) -> i64" "return echo_visible(e) + echo_visible(e);");
  rejects "an array as visible side makes an echo non-copyable"
    (f "e: echo[i64, [i64; 2]]) -> i64" "return echo_witness(e) + echo_witness(e);");
  accepts "an array holding echoes may be passed on"
    (f "a: [Box; 2]) -> [Box; 2]" "return a;");
  rejects "an array holding echoes may not be dropped" (f "a: [Box; 2]) -> i64" "return 0;");
  rejects "an array holding echoes may not be used twice"
    ("struct Two { x: [Box; 2], y: [Box; 2] } "
     ^ f "a: [Box; 2]) -> Two" "return Two { x: a, y: a };");
  rejects "taking one element would lose the others"
    (f "a: [Box; 2]) -> i64" "return take(a[0]);")

(* Contract A4.  The grammar cannot produce these types, so the rule is tested
   on the types themselves.  If a syntax check here starts to fail, the contract
   and [Typecheck.holds_echo] need another look. *)
let test_echo_and_types_without_syntax () =
  let i64 = Ast.TPrim Ast.TI64 in
  let non_copyable msg t =
    Alcotest.(check bool) (msg ^ " as witness") false (Typecheck.is_copyable (TEcho (t, i64)));
    Alcotest.(check bool) (msg ^ " as visible side") false (Typecheck.is_copyable (TEcho (i64, t))) in
  non_copyable "trace" Ast.TTrace;
  non_copyable "reference" (Ast.TRef i64);
  non_copyable "function" (Ast.TFun ([ i64 ], i64));
  let param t = Printf.sprintf "fn f(x: %s) -> () { } fn main() -> () { }" t in
  List.iter (fun t ->
    match Parse.parse_string (param t) with
    | Ok _ -> Alcotest.failf "%s has syntax now" t
    | Error _ -> ()
  ) [ "&i64"; "&mut i64"; "fn(i64) -> i64" ];
  match (parse_ok (param "Trace")).declarations with
  | { decl_desc = DFunction { params = [ (_, t) ]; _ }; _ } :: _ ->
    Alcotest.(check bool) "Trace names a struct" true (t = Ast.TStruct "Trace")
  | _ -> Alcotest.fail "expected a function with one parameter"

(* A value of type S60 would hold 2^60 echoes, so they can never be listed. *)
let test_echo_deeply_nested_structs () =
  let level i = Printf.sprintf "struct S%d { a: S%d, b: S%d } " i (i - 1) (i - 1) in
  let deep functions =
    cargo ("struct S0 { e: echo[Cargo, i64] } "
           ^ String.concat "" (List.init 60 (fun i -> level (i + 1)))
           ^ functions ^ " fn main() -> () { }") in
  accepts "only declared" (deep "");
  accepts "passed on whole" (deep "fn f(s: S60) -> S60 { let t = s; return t; }");
  accepts "taken apart and rebuilt"
    (deep "fn f(s: S60) -> S60 { return S60 { a: s.b, b: S59 { a: s.a.b, b: s.a.a } }; }");
  accepts "swapped, branched on and reassigned"
    (deep "struct P { x: S60, y: S60 } fn f(s: S60, t: S60, c: bool) -> P { swap(s, t); \
           if c { s = S60 { a: s.b, b: s.a }; } for i in 0..3 { let n = i; } \
           return P { x: s, y: t }; }");
  rejects "dropped" (deep "fn f(s: S60) -> () { }");
  rejects "half dropped" (deep "fn f(s: S60) -> S59 { return s.a; }");
  rejects "passed on after a part was moved out"
    (deep "fn f(s: S60) -> S60 { let t = s.a.b; return s; }")

(* ============================================================================
   TEST SUITE
   ============================================================================ *)

let () =
  Alcotest.run "Oblíbený Conformance" [
    "valid-programs", [
      Alcotest.test_case "empty main" `Quick test_valid_empty_main;
      Alcotest.test_case "let binding" `Quick test_valid_let_binding;
      Alcotest.test_case "for-range loop" `Quick test_valid_for_range;
      Alcotest.test_case "non-recursive call" `Quick test_valid_non_recursive_call;
      Alcotest.test_case "acyclic call chain" `Quick test_accept_acyclic_call_chain;
    ];
    "recursion-rejection", [
      Alcotest.test_case "direct recursion" `Quick test_reject_direct_recursion;
      Alcotest.test_case "mutual recursion" `Quick test_reject_mutual_recursion;
      Alcotest.test_case "three-way cycle" `Quick test_reject_three_way_cycle;
    ];
    "evaluation", [
      Alcotest.test_case "produces trace" `Quick test_eval_produces_trace;
      Alcotest.test_case "incr/decr reversible" `Quick test_eval_incr_decr_reversible;
      Alcotest.test_case "swap reversible" `Quick test_eval_swap_reversible;
      Alcotest.test_case "xor self-inverse" `Quick test_eval_xor_self_inverse;
    ];
    "resource-bounds", [
      Alcotest.test_case "loops in callees are counted" `Quick test_bound_counts_loops_in_callees;
      Alcotest.test_case "reversed range is empty" `Quick test_bound_reversed_range_is_empty;
      Alcotest.test_case "overflowing bound saturates" `Quick test_bound_saturates;
      Alcotest.test_case "analysis of a recursive program ends" `Quick test_analyze_recursive_program_ends;
      Alcotest.test_case "for-range counts in int64" `Quick test_for_range_counts_in_int64;
    ];
    "type-soundness", [
      Alcotest.test_case "return types are checked" `Quick test_return_types;
      Alcotest.test_case "missing return is rejected" `Quick test_missing_return;
      Alcotest.test_case "loop variable" `Quick test_loop_variable;
      Alcotest.test_case "constants" `Quick test_constants;
      Alcotest.test_case "let is immutable" `Quick test_immutable_let;
      Alcotest.test_case "blocks have their own scope" `Quick test_block_scope;
      Alcotest.test_case "struct literals" `Quick test_struct_literals;
      Alcotest.test_case "main has no parameters" `Quick test_main_has_no_parameters;
      Alcotest.test_case "linear echo: swap" `Quick test_echo_linear_swap;
      Alcotest.test_case "linear echo: early return" `Quick test_echo_linear_return;
      Alcotest.test_case "linear echo: scopes" `Quick test_echo_linear_scopes;
      Alcotest.test_case "linear echo: loops" `Quick test_echo_linear_loops;
      Alcotest.test_case "echo in a struct: used once" `Quick test_echo_field_used_once;
      Alcotest.test_case "echo in a struct: not dropped" `Quick test_echo_field_not_dropped;
      Alcotest.test_case "echo in a struct: swap and loops" `Quick test_echo_field_swap_and_loops;
      Alcotest.test_case "echo projection keeps a nested echo" `Quick test_echo_projection_keeps_residue;
      Alcotest.test_case "echo in deeply nested structs" `Quick test_echo_deeply_nested_structs;
      Alcotest.test_case "echo and arrays" `Quick test_echo_and_arrays;
      Alcotest.test_case "echo and types without syntax" `Quick test_echo_and_types_without_syntax;
      Alcotest.test_case "echo in a struct: types" `Quick test_echo_field_types;
    ];
    "parsing", [
      Alcotest.test_case "a condition ends at the brace" `Quick test_parse_condition_ends_at_brace;
      Alcotest.test_case "blocks may have a value" `Quick test_parse_block_value;
      Alcotest.test_case "else if" `Quick test_parse_else_if;
      Alcotest.test_case "consecutive statements" `Quick test_parse_consecutive_statements;
      Alcotest.test_case "operator precedence" `Quick test_parse_precedence;
    ];
    "reversibility", [
      Alcotest.test_case "an update amount cannot read its target" `Quick test_update_amount_excludes_target;
    ];
    "locations", [
      Alcotest.test_case "type errors" `Quick test_type_error_location;
      Alcotest.test_case "syntax errors" `Quick test_syntax_error_location;
      Alcotest.test_case "recursion" `Quick test_recursion_location;
      Alcotest.test_case "language server range" `Quick test_lsp_range;
      Alcotest.test_case "language server range is in UTF-16" `Quick test_lsp_range_is_utf16;
    ];
    "echo-types", [
      Alcotest.test_case "echo program typechecks" `Quick test_echo_typechecks;
      Alcotest.test_case "echo program is valid constrained form" `Quick test_echo_no_constraint_violations;
      Alcotest.test_case "echo program evaluates" `Quick test_echo_evaluates;
      Alcotest.test_case "non-injective: distinct witnesses, equal visible" `Quick test_echo_non_injective;
      Alcotest.test_case "echo_visible requires echo type" `Quick test_echo_visible_requires_echo;
      Alcotest.test_case "echo is not structurally comparable (==)" `Quick test_echo_not_comparable;
      Alcotest.test_case "copyable echo is unrestricted" `Quick test_echo_copyable_unrestricted;
      Alcotest.test_case "non-copyable echo: single use ok" `Quick test_echo_noncopyable_single_use_ok;
      Alcotest.test_case "non-copyable echo: double use rejected" `Quick test_echo_noncopyable_double_use_rejected;
      Alcotest.test_case "non-copyable visible side is affine (A or B)" `Quick test_echo_noncopyable_visible_is_affine;
      Alcotest.test_case "non-copyable echo: drop without consume rejected" `Quick test_echo_noncopyable_drop_rejected;
      Alcotest.test_case "non-copyable echo: overwrite live value rejected" `Quick test_echo_noncopyable_overwrite_rejected;
      Alcotest.test_case "non-copyable echo: overwrite after consume ok" `Quick test_echo_noncopyable_overwrite_after_consume_ok;
      Alcotest.test_case "echo does not bypass recursion checks" `Quick test_echo_does_not_bypass_recursion;
      Alcotest.test_case "echo memory bounded (witness + visible)" `Quick test_echo_memory_bounded;
    ];
  ]
