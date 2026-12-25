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
