(* Adversarial soundness tests - Round 9: Deep type system interactions *)
open Lambda_tool

let test name prog_str =
  Printf.printf "=== %s ===\n" name;
  match Lambda_tool.parse_string prog_str with
  | Error e -> Printf.printf "PARSE ERROR: %s\n\n" e
  | Ok prog ->
    match Typing.check_program prog with
    | Error errs ->
      Printf.printf "TYPE ERROR (rejected):\n";
      List.iter (fun e -> Printf.printf "  %s\n" (Typing.format_error e)) errs;
      Printf.printf "\n"
    | Ok (ty, _eff) ->
      Printf.printf "TYPE CHECKS as: %s\n" (Syntax.pretty_ty ty);
      match Eval.eval_program prog with
      | Error e -> Printf.printf "RUNTIME ERROR: %s  *** BUG ***\n\n" (Eval.pretty_runtime_error e)
      | Ok v -> Printf.printf "EVALUATES TO: %s\n\n" (Eval.string_of_value v)

let () =
  (* ========== CRITICAL: Can a Result escape through being stored as
     a non-Result-typed value via unification? ========== *)

  (* If we have fn x: a => {val = x}, the record check rejects Result
     in field value. BUT: what if x is already bound to a non-Result
     and then we call the function with a Result? *)
  test "Escape1: fn taking a, storing in record, called with Ok"
    {|let wrap = fn x: a => {val = x} in
      let r1 = wrap 42 in
      let r2 = wrap (Ok 1) in
      r1|};
  (* wrap: a -> {val: a}. wrap 42 unifies a = Int.
     wrap (Ok 1): tries to unify Int with Result<Int, _>. Fails. *)

  (* What if we use different TVars? *)
  test "Escape2: Different TVar, storing in record with Ok"
    {|let wrap = fn x: b => {val = x} in
      wrap (Ok 1)|};
  (* wrap: b -> {val: b}. wrap (Ok 1): b = Result<Int, _>.
     The record field has Result type.
     But wait - infer_record_fields checks for Result-typed values!
     In infer mode, we go through Lam infer -> infer body.
     Body is Record([("val", Var("x"))]).
     infer_record_fields: for each field, infer the value.
     x has type b in context. After apply_subst, it's still b (unresolved).
     resolved = apply_subst b = b (TVar "b", no entry in subst yet).
     Match resolved: TVar "b" is not TResult, so passes.
     Then when we call wrap (Ok 1), check_application checks arg against
     b (inner of TLinear or just b). Unifies b with Result<Int, _>.
     But the record field type was already computed as b!
     After unification, b = Result<Int, _>, so the field type is now Result.
     But the check was done when b was still a TVar!

     Let's see what actually happens... *)

  (* Here's the key: the Lam body is checked ONCE when the Lam is type-checked.
     At that point, b is unresolved, so the Result check in infer_record_fields passes.
     Later, when wrap is applied to Ok 1, b gets unified to Result<Int, _>.
     But the record's field type is already determined as b.
     The final type of `wrap (Ok 1)` is {val: b} where b = Result<Int, _>.
     After apply_subst, it's {val: Result<Int, _>}.

     Is this caught by the top-level Result check? The top-level type is
     {val: Result<Int, _>}, not Result itself. So the top-level check passes.
     We have a record containing a Result that was never matched! *)

  (* Already tested in round 1 - Attack 2. It type-checked as a record. *)
  (* Let me verify we can EXTRACT the unhandled Result: *)
  test "Escape3: Extract Result from record, never match it"
    {|let wrap = fn x: b => {val = x} in
      (wrap (Ok 1)).val|};
  (* This should give Result<Int, _> at top level.
     The top-level check SHOULD catch this. *)

  test "Escape4: Store Result in record, project, match"
    {|let wrap = fn x: b => {val = x} in
      let r = wrap (Ok 1) in
      match r.val { Ok(v) => v, Err(e) => 0 }|};

  (* ========== CRITICAL: Ok/Err in infer_record_fields with late unification ========== *)
  (* The real question is: can we get a record containing an unmatched Result
     as the final value of a program? *)
  test "Escape5: Record with Result field as top-level value"
    {|let wrap = fn x: b => {val = x} in
      wrap (Ok 1)|};
  (* This has type {val: Result<Int, _>}. The top-level check checks for
     TResult at the outermost level. {val: Result<...>} is TRecord, not TResult.
     So the top-level check does NOT reject it.
     But is this actually a soundness violation?
     The Result IS in the value, but it's not an unhandled Result at top level.
     It's a record containing a Result. The RECORD is the top-level value.
     The question is: is a record-containing-a-Result considered "unhandled"? *)

  (* According to Guarantee 1, all Results must be pattern-matched.
     If the program returns a record containing an unmatched Result,
     the caller (the host system) gets a value with an unmatched Result inside.
     This could be argued as a violation. *)

  (* Let me also check: can we put a Result into a List? *)
  test "Escape6: List containing Result"
    {|[Ok 1]|};

  test "Escape7: Cons with Result head"
    {|[Ok 1 | []: Int]|};

  (* ========== ATTACK: Use match with scrutinee that has wrong type at runtime ========== *)
  (* Direct AST construction to bypass parser limitations *)

  (* ========== ATTACK: Traverse returning Result<List Result<...>, E> ========== *)
  test "Traverse1: Traverse function returning Result of Result"
    {|match traverse (fn x: Int => Ok (Ok x)) [1, 2] {
        Ok(xs) => xs,
        Err(e) => []: Result<Int, String>
      }|};

  (* ========== ATTACK: Higher-order use of traverse ========== *)
  test "HO1: Traverse as higher-order function value"
    {|tool fetch: String -{Network}-> String;
      let t = tool fetch in
      match traverse t ["a", "b"] { Ok(xs) => xs, Err(e) => []: String }|};

  (* ========== ATTACK: Capture tool reference, use in map (should be rejected) ========== *)
  test "HO2: Tool reference in map"
    {|tool fetch: Int -{Read}-> Int;
      let t = tool fetch in
      map t [1, 2, 3]|};

  (* t: Int -{Read}-> Result<Int, String>. map expects pure function.
     Also, map rejects Result-returning function.
     Should get EffectViolation or UnhandledResult. *)

  (* ========== ATTACK: Check if use discards the wrong thing ========== *)
  test "Use1: use with result of tool"
    {|tool fetch: String -{Read}-> Int;
      match exec tool fetch "x" { Ok(v) => use v in 42, Err(e) => 0 }|};

  (* v is Int. use v in 42: evaluates v (Int), discards, returns 42. Fine. *)

  (* ========== ATTACK: Filter predicate that matches Result via TVar ========== *)
  test "Filter1: Filter pred returns TVar unified to Bool"
    {|let pred = fn x: a => true in
      filter pred [1, 2, 3]|};
  (* pred: a -> Bool. filter checks TArrow(a, _, TBool) - pattern matches.
     Then check list against TList a. a unifies to Int. Fine. *)

  test "Filter2: Filter pred applied to wrong type list"
    {|let pred = fn x: Int => x > 0 in
      filter pred ["hello", "world"]|};

  (* ========== ATTACK: Deeply nested record access ========== *)
  test "Deep1: Triple nested record"
    {|{a = {b = {c = 42}}}.a.b.c|};

  test "Deep2: Record with function field"
    {|let r = {f = fn x: Int => x + 1} in
      r.f 42|};

  (* ========== ATTACK: Shadowing interactions ========== *)
  test "Shadow1: Let binding shadows outer variable"
    {|let x = 42 in
      let x = "hello" in
      x|};

  test "Shadow2: Lambda param shadows let binding"
    {|let x = 42 in
      (fn x: String => x) "hello"|};

  test "Shadow3: Match var shadows outer Result"
    {|tool fetch: String -{Read}-> Int;
      let r = exec tool fetch "x" in
      match r { Ok(r) => r, Err(e) => 0 }|};
  (* Ok(r) shadows the outer r. The match consumes the outer r.
     Inside Ok branch, r is the ok value (Int), not the Result. *)

  (* ========== ATTACK: What if we shadow a Result variable in a match,
     and the original is never consumed? ========== *)
  test "Shadow4: Shadow Result var in Ok branch, use in Err"
    {|tool fetch: String -{Read}-> Int;
      let r = exec tool fetch "x" in
      match Ok 0 {
        Ok(r) => r,
        Err(e) => match r { Ok(v) => v, Err(e2) => 0 }
      }|};
  (* The outer r (Result) is shadowed by Ok(r) in the Ok branch.
     In the Err branch, r refers to the outer Result.
     result_is_consumed "r" (Match ...):
     scrut is Ok 0, not r. scrutinee_consumes returns true (r not in free_vars of Ok 0).
     ok_branch: ok_var is "r" so ok_shadowed = true.
     err_branch: err_var is "e" so err_shadowed = false.
     in_ok = not true && ... = false.
     in_err = not false && StringSet.mem "r" (free_vars err_branch).
     err_branch = Match(Var "r", ...). r IS free. in_err = true.
     Check: in_ok = in_err? false = true? NO. Returns false.
     So result_is_consumed returns false. Rejected. Correct! *)

  test "Shadow5: Shadow Result var in BOTH branches"
    {|tool fetch: String -{Read}-> Int;
      let r = exec tool fetch "x" in
      match Ok 0 {
        Ok(r) => r,
        Err(r) => 0
      }|};
  (* ok_var = "r", err_var = "r". Both shadow outer r.
     in_ok = false (ok_shadowed), in_err = false (err_shadowed).
     in_ok = in_err? true = true? NO wait: false = false? YES.
     (not in_ok || all_uses_consumed) = (not false || ...) = true.
     Same for in_err.
     Returns true from branch check.

     But then: r is consumed (scrutinee_consumes says true since r is not in Ok 0).
     Wait: scrutinee_consumes checks if r IS the scrutinee. scrut is Ok(_, Int(_, 0)).
     match scrut with Var(_, name) -> name = var? No, it's Ok.
     Fallback: not (StringSet.mem var (free_vars scrut)).
     free_vars of Ok(_, Int(_, 0)) = empty. So true.

     But wait: r is free in the TERM (the entire Match) because...
     Actually, the ok_var and err_var SHADOW r. So r is NOT free in the match body.
     free_vars of Match: union of free_vars(scrut), remove ok_var from ok_branch,
     remove err_var from err_branch.
     ok_branch = Var "r", ok_var = "r". free_vars(ok_branch) - {r} = empty.
     err_branch = Int 0, err_var = "r". free_vars(err_branch) - {r} = empty.
     scrut = Ok 0. free_vars(scrut) = empty.
     Total free_vars = empty. r is NOT free.

     Back in result_is_consumed: if not (StringSet.mem "r" (free_vars term)):
     true -> returns false!
     So the Result is NOT consumed. Rejected. Correct! *)

  ()
