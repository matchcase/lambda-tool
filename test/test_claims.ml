(** Tests verifying paper claims about λ-Tool guarantees *)

open Lambda_tool

(* Test helpers *)
let parse_and_check s =
  match Lambda_tool.parse_string s with
  | Error e -> Error (`Parse e)
  | Ok prog ->
    match Typing.check_program prog with
    | Error errs -> Error (`Type errs)
    | Ok (ty, eff) -> Ok (ty, eff)

let should_typecheck s () =
  match parse_and_check s with
  | Ok _ -> ()
  | Error (`Parse e) -> Alcotest.fail ("Parse error: " ^ e)
  | Error (`Type errs) ->
    let msg = String.concat "\n" (List.map Typing.format_error errs) in
    Alcotest.fail ("Type error: " ^ msg)

let should_fail_typecheck s () =
  match parse_and_check s with
  | Error (`Type _) -> ()  (* Expected: type error *)
  | Error (`Parse e) -> Alcotest.fail ("Unexpected parse error: " ^ e)
  | Ok (ty, _) ->
    Alcotest.fail ("Expected type error but got type: " ^ Syntax.show_ty ty)

let should_have_effects expected_effs s () =
  match parse_and_check s with
  | Error (`Parse e) -> Alcotest.fail ("Parse error: " ^ e)
  | Error (`Type errs) ->
    let msg = String.concat "\n" (List.map Typing.format_error errs) in
    Alcotest.fail ("Type error: " ^ msg)
  | Ok (_ty, eff) ->
    if Effects.equal eff expected_effs then ()
    else Alcotest.fail (
      "Expected effects " ^ Effects.show expected_effs ^
      " but got " ^ Effects.show eff)

let should_eval_to pred desc s () =
  match Lambda_tool.parse_string s with
  | Error e -> Alcotest.fail ("Parse error: " ^ e)
  | Ok prog ->
    match Typing.check_program prog with
    | Error errs ->
      let msg = String.concat "\n" (List.map Typing.format_error errs) in
      Alcotest.fail ("Type error: " ^ msg)
    | Ok _ ->
      match Eval.eval_program prog with
      | Error e -> Alcotest.fail ("Runtime error: " ^ Eval.show_runtime_error e)
      | Ok v ->
        if pred v then ()
        else Alcotest.fail ("Expected " ^ desc ^ " but got: " ^ Eval.string_of_value v)

(* =============================================================================
   PAPER FIGURE 1 (Section 2 - Motivation)
   ============================================================================= *)

let test_figure1 =
  let open Alcotest in
  [
    test_case "Paper Figure 1 - complete example" `Quick
      (should_typecheck {|
        tool query: String -{Read}-> {rows: List {id: Int, name: String}};
        tool send_email: {to: String, body: String} -{Write}-> {sent: Bool};
        let get_name = fn row: {id: Int, name: String} => row.name in
        match exec tool query "SELECT * FROM users" {
          Ok(result) => map get_name result.rows,
          Err(e) => []: String
        }
      |});

    test_case "Field access on missing field FAILS" `Quick
      (should_fail_typecheck {|
        let row = {id = 1, name = "Alice"} in row.email
      |});
  ]

(* =============================================================================
   GUARANTEE 1: No Unhandled Errors (Result types)
   ============================================================================= *)

let test_guarantee1 =
  let open Alcotest in
  [
    test_case "Result matching - Ok case" `Quick
      (should_typecheck "match Ok 42 { Ok(x) => x, Err(e) => 0 }");

    test_case "Result matching - tool result" `Quick
      (should_typecheck {|
        tool query: String -{Read}-> Int;
        match exec tool query "x" { Ok(v) => v, Err(e) => 0 }
      |});

    test_case "Result matching - both branches same type" `Quick
      (should_typecheck {|
        tool fetch: String -{Read}-> String;
        match exec tool fetch "x" { Ok(s) => s, Err(e) => "default" }
      |});

    test_case "Unhandled top-level Result rejected" `Quick
      (should_fail_typecheck {|
        tool fetch: String -{Read}-> Int;
        exec tool fetch "x"
      |});

    test_case "Unhandled let-bound Result rejected" `Quick
      (should_fail_typecheck {|
        tool fetch: String -{Read}-> Int;
        let r = exec tool fetch "x" in 42
      |});

    test_case "Result discarded via lambda rejected" `Quick
      (should_fail_typecheck {|
        (fn r: Result<Int, String> => 42) (Ok 1)
      |});

    test_case "Result used in lambda body OK" `Quick
      (should_typecheck {|
        (fn r: Result<Int, String> => match r { Ok(x) => x, Err(e) => 0 }) (Ok 1)
      |});
  ]

(* =============================================================================
   GUARANTEE 1b: Result escape route tests
   ============================================================================= *)

let test_guarantee1_escapes =
  let open Alcotest in
  [
    test_case "Result in equality FAILS" `Quick
      (should_fail_typecheck {|
        (fn r: Result<Int, String> =>
          match r { Ok(x) => r == r, Err(e) => false }) (Ok 1)
      |});

    test_case "Result in record field FAILS" `Quick
      (should_fail_typecheck {|
        tool fetch: Int -{Read}-> Int;
        {val = exec tool fetch 1}
      |});

    test_case "Result in list element FAILS" `Quick
      (should_fail_typecheck {|
        tool fetch: Int -{Read}-> Int;
        [exec tool fetch 1]
      |});

    test_case "Result discarded in let body FAILS" `Quick
      (should_fail_typecheck {|
        tool fetch: String -{Read}-> Int;
        let r = exec tool fetch "x" in 42
      |});

    test_case "Result rebound then matched OK" `Quick
      (should_typecheck {|
        tool fetch: String -{Read}-> Int;
        let r = exec tool fetch "x" in
        let s = r in
        match s { Ok(v) => v, Err(e) => 0 }
      |});

    test_case "Result rebound then discarded FAILS" `Quick
      (should_fail_typecheck {|
        tool fetch: String -{Read}-> Int;
        let r = exec tool fetch "x" in
        let s = r in 42
      |});

    test_case "Result matched inline OK" `Quick
      (should_typecheck {|
        tool fetch: String -{Read}-> Int;
        match exec tool fetch "x" { Ok(v) => v, Err(e) => 0 }
      |});

    test_case "Deeply nested Result rebinding OK" `Quick
      (should_typecheck {|
        tool fetch: String -{Read}-> Int;
        let a = exec tool fetch "x" in
        let b = a in
        let c = b in
        match c { Ok(v) => v, Err(e) => 0 }
      |});

    test_case "Deeply nested Result rebinding then discard FAILS" `Quick
      (should_fail_typecheck {|
        tool fetch: String -{Read}-> Int;
        let a = exec tool fetch "x" in
        let b = a in
        let c = b in
        42
      |});

    test_case "Result discarded via use FAILS" `Quick
      (should_fail_typecheck "use (Ok 1) in 42");

    test_case "Result from tool discarded via use FAILS" `Quick
      (should_fail_typecheck {|
        tool fetch: String -{Read}-> Int;
        use (exec tool fetch "x") in 42
      |});

    test_case "Result produced by map FAILS" `Quick
      (should_fail_typecheck {|
        map (fn x: Int => Ok x) [1, 2, 3]
      |});

    test_case "map with non-Result function OK" `Quick
      (should_typecheck {|
        map (fn x: Int => x) [1, 2, 3]
      |});

    test_case "Result matched in dead If branch FAILS" `Quick
      (should_fail_typecheck {|
        tool fetch: String -{Read}-> String;
        let r = exec tool fetch "hello" in
        if false then
          match r { Ok(v) => v, Err(e) => e }
        else
          "error silently dropped"
      |});

    test_case "Result matched in both If branches OK" `Quick
      (should_typecheck {|
        tool fetch: String -{Read}-> String;
        let r = exec tool fetch "hello" in
        if true then
          match r { Ok(v) => v, Err(e) => "err" }
        else
          match r { Ok(v) => v, Err(e) => "default" }
      |});

    test_case "Result used as if-condition FAILS" `Quick
      (should_fail_typecheck {|
        tool fetch: String -{Read}-> Bool;
        let r = exec tool fetch "x" in
        if r then 1 else 0
      |});

    test_case "Result matched in only Ok branch of Match FAILS" `Quick
      (should_fail_typecheck {|
        tool fetch: String -{Read}-> Int;
        tool check: Int -{Read}-> Int;
        let r = exec tool fetch "x" in
        match exec tool check 1 {
          Ok(v) => match r { Ok(x) => x, Err(e) => 0 },
          Err(e) => 0
        }
      |});
  ]

(* =============================================================================
   GUARANTEE 2: No Missing Field Errors (Row types)
   ============================================================================= *)

let test_guarantee2 =
  let open Alcotest in
  [
    test_case "Row type - field exists" `Quick
      (should_typecheck "{name = \"Alice\", age = 30}.name");

    test_case "Row type - field missing FAILS" `Quick
      (should_fail_typecheck "{name = \"Alice\"}.age");

    test_case "Row type - nested record access" `Quick
      (should_typecheck {|
        tool query: String -{Read}-> {rows: List {id: Int, name: String}};
        match exec tool query "x" {
          Ok(r) => r.rows,
          Err(e) => []: {id: Int, name: String}
        }
      |});

    test_case "Row type - deep nesting" `Quick
      (should_typecheck {|
        let rec = {outer = {inner = 42}} in rec.outer.inner
      |});
  ]

(* =============================================================================
   GUARANTEE 3: No Unsafe Retry (Linear types)
   ============================================================================= *)

let test_guarantee3 =
  let open Alcotest in
  [
    test_case "Linear param - single use OK" `Quick
      (should_typecheck "fn token: !Int => token");

    test_case "Linear param - double use FAILS" `Quick
      (should_fail_typecheck "fn token: !Int => let x = token in let y = token in x");

    test_case "Linear param - unused FAILS" `Quick
      (should_fail_typecheck "fn token: !Int => 42");

    test_case "Non-linear param - double use OK" `Quick
      (should_typecheck "fn x: Int => let a = x in let b = x in a");

    test_case "use construct - simple" `Quick
      (should_typecheck "use 42 in 0");

    (* Context splitting: both branches must use linear var equally *)
    test_case "Linear in if - both branches use: OK" `Quick
      (should_typecheck "fn token: !Int => if true then token else token");

    test_case "Linear in if - only one branch: FAILS" `Quick
      (should_fail_typecheck "fn token: !Int => if true then token else 0");

    test_case "Linear in match - both branches use: OK" `Quick
      (should_typecheck {|
        fn token: !Int =>
          match Ok 1 {
            Ok(x) => token,
            Err(e) => token
          }
      |});

    test_case "Linear in match - only Ok branch: FAILS" `Quick
      (should_fail_typecheck {|
        fn token: !Int =>
          match Ok 1 {
            Ok(x) => token,
            Err(e) => 0
          }
      |});

    test_case "Linear in condition - not in branches: OK" `Quick
      (should_typecheck "fn token: !Int => if token == 0 then 1 else 2");

    test_case "Linear in condition AND branch: FAILS" `Quick
      (should_fail_typecheck "fn token: !Int => if token == 0 then token else 0");

    test_case "Linear captured by closure: FAILS" `Quick
      (should_fail_typecheck "fn token: !Int => (fn x: Int => token) 1");

    test_case "Linear captured by closure in map: FAILS" `Quick
      (should_fail_typecheck "fn token: !Int => map (fn x: Int => token) [1, 2, 3]");

    test_case "Runtime: linear param creates VLinear" `Quick
      (fun () ->
        (* (fn token: !Int => token) 42 should produce VInt 42 *)
        match parse_and_check "(fn token: !Int => token) 42" with
        | Error (`Parse e) -> Alcotest.fail ("Parse error: " ^ e)
        | Error (`Type errs) ->
          let msg = String.concat "\n" (List.map Typing.format_error errs) in
          Alcotest.fail ("Type error: " ^ msg)
        | Ok _ ->
          match Lambda_tool.parse_string "(fn token: !Int => token) 42" with
          | Error e -> Alcotest.fail ("Parse error: " ^ e)
          | Ok prog ->
            match Eval.eval_program prog with
            | Error e -> Alcotest.fail ("Runtime error: " ^ Eval.show_runtime_error e)
            | Ok (Eval.VInt 42) -> ()
            | Ok v -> Alcotest.fail ("Expected VInt 42, got: " ^ Eval.string_of_value v));

    test_case "Runtime: linear double use detected" `Quick
      (fun () ->
        (* Manually test: VLinear used flag enforced at runtime *)
        let linear_val = Eval.VLinear (Eval.VInt 1, ref false) in
        let env = [("x", linear_val)] in
        let term = Syntax.Let (Syntax.dummy_loc, "a", Syntax.Var (Syntax.dummy_loc, "x"),
                     Syntax.Var (Syntax.dummy_loc, "x")) in
        match Eval.eval_with_fuel 100 env [] term with
        | Result.Error (Eval.LinearAlreadyUsed _) -> ()
        | Result.Ok _ -> Alcotest.fail "Expected LinearAlreadyUsed error"
        | Result.Error e -> Alcotest.fail ("Expected LinearAlreadyUsed, got: " ^ Eval.show_runtime_error e));
  ]

(* =============================================================================
   GUARANTEE 4: Termination (Bounded iteration)
   ============================================================================= *)

let test_guarantee4 =
  let open Alcotest in
  [
    test_case "map - identity" `Quick
      (should_typecheck "map (fn x: Int => x) [1, 2, 3]");

    test_case "filter - always true" `Quick
      (should_typecheck "filter (fn x: Int => true) [1, 2, 3]");

    test_case "fold - sum" `Quick
      (should_typecheck "fold (fn acc: Int => fn x: Int => acc) 0 [1, 2, 3]");

    test_case "traverse - effectful map" `Quick
      (should_typecheck {|
        tool fetch: String -{Network}-> String;
        match traverse (tool fetch) ["a", "b"] {
          Ok(xs) => xs,
          Err(e) => []: String
        }
      |});

    test_case "traverse - with lambda" `Quick
      (should_typecheck {|
        tool fetch: String -{Network}-> String;
        match traverse (fn s: String => exec tool fetch s) ["a", "b"] {
          Ok(xs) => xs,
          Err(e) => []: String
        }
      |});
  ]

(* =============================================================================
   PTC EXAMPLES (Paper Section 6.2)
   ============================================================================= *)

let test_ptc_examples =
  let open Alcotest in
  [
    test_case "PTC Example 1 - Regional aggregation" `Quick
      (should_typecheck {|
        tool query: String -{Read}-> {revenue: Int};
        match traverse (fn r: String => exec tool query r) ["West", "East"] {
          Ok(results) => map (fn r: {revenue: Int} => r.revenue) results,
          Err(e) => []: Int
        }
      |});

    test_case "PTC Example 2 - Log filtering" `Quick
      (should_typecheck {|
        tool fetch_logs: String -{Network}-> List String;
        match exec tool fetch_logs "server" {
          Ok(logs) => filter (fn l: String => true) logs,
          Err(e) => []: String
        }
      |});

    test_case "PTC Case study - Section 6.5" `Quick
      (should_typecheck {|
        tool query: {region: String} -{Read}-> {revenue: Int};
        let regions = ["West", "East", "Central"] in
        match traverse (fn r: String => exec tool query {region = r}) regions {
          Ok(results) => map (fn r: {revenue: Int} => r.revenue) results,
          Err(e) => []: Int
        }
      |});
  ]

(* =============================================================================
   ADDITIONAL EDGE CASES
   ============================================================================= *)

let test_edge_cases =
  let open Alcotest in
  [
    test_case "Empty list with element type" `Quick
      (should_typecheck "[]: Int");

    test_case "Empty list with record element type" `Quick
      (should_typecheck "[]: {id: Int, name: String}");

    test_case "Nested match" `Quick
      (should_typecheck {|
        tool fetch: Int -{Read}-> Int;
        tool process: Int -{Read}-> Int;
        match exec tool fetch 1 {
          Ok(v) => match exec tool process v {
            Ok(r) => r,
            Err(e) => 0
          },
          Err(e) => 0
        }
      |});

    test_case "Map with projection" `Quick
      (should_typecheck {|
        let records = [{id = 1, name = "a"}, {id = 2, name = "b"}] in
        map (fn r: {id: Int, name: String} => r.name) records
      |});

    test_case "exec on non-tool closure" `Quick
      (should_typecheck {|
        let f = fn x: Int => x + 1 in
        exec f 42
      |});

    test_case "exec on lambda directly" `Quick
      (should_typecheck "exec (fn x: Int => x) 42");

    test_case "deeply nested arrow effects in check_arrow_effects" `Quick
      (should_fail_typecheck
        "tool query: String -{Read}-> Int;\n\
         let f = fn a: Int => fn x: Int => \
           match exec tool query \"x\" { Ok(v) => v, Err(e) => 0 } in \
         (fn g: Int -{Pure}-> Int -{Pure}-> Int => (g 1) 2) f");
  ]

(* =============================================================================
   EVAL-LEVEL CORRECTNESS TESTS
   ============================================================================= *)

let test_eval =
  let open Alcotest in
  [
    test_case "fold computes sum" `Quick
      (should_eval_to
        (function Eval.VInt 15 -> true | _ -> false)
        "VInt 15"
        "fold (fn acc: Int => fn x: Int => acc + x) 0 [1, 2, 3, 4, 5]");

    test_case "filter selects elements" `Quick
      (should_eval_to
        (function Eval.VList [Eval.VInt 3; Eval.VInt 4; Eval.VInt 5] -> true | _ -> false)
        "VList [3, 4, 5]"
        "filter (fn x: Int => x > 2) [1, 2, 3, 4, 5]");

    test_case "map transforms elements" `Quick
      (should_eval_to
        (function Eval.VList [Eval.VInt 2; Eval.VInt 4; Eval.VInt 6] -> true | _ -> false)
        "VList [2, 4, 6]"
        "map (fn x: Int => x + x) [1, 2, 3]");

    test_case "traverse success collects results" `Quick
      (should_eval_to
        (function Eval.VList [Eval.VInt 2; Eval.VInt 4] -> true | _ -> false)
        "VList [2, 4]"
        {|
          match traverse (fn x: Int => Ok (x + x)) [1, 2] {
            Ok(xs) => xs,
            Err(e) => []: Int
          }
        |});

    test_case "short-circuit And: false && _ skips right" `Quick
      (should_eval_to
        (function Eval.VBool false -> true | _ -> false)
        "VBool false"
        "false && true");

    test_case "short-circuit Or: true || _ skips right" `Quick
      (should_eval_to
        (function Eval.VBool true -> true | _ -> false)
        "VBool true"
        "true || false");

    test_case "use evaluates resource then body" `Quick
      (should_eval_to
        (function Eval.VInt 42 -> true | _ -> false)
        "VInt 42"
        "use 99 in 42");

    test_case "nested fold and map" `Quick
      (should_eval_to
        (function Eval.VInt 12 -> true | _ -> false)
        "VInt 12"
        "fold (fn acc: Int => fn x: Int => acc + x) 0 (map (fn x: Int => x * 2) [1, 2, 3])");

    test_case "record equality is order-insensitive" `Quick
      (should_eval_to
        (function Eval.VBool true -> true | _ -> false)
        "VBool true"
        "{a = 1, b = 2} == {b = 2, a = 1}");

    test_case "pure program has empty effects" `Quick
      (should_have_effects Effects.empty "1 + 2");

    test_case "tool exec propagates Read effect" `Quick
      (should_have_effects
        (Effects.singleton Effects.Read)
        {|tool query: String -{Read}-> Int;
          match exec tool query "x" { Ok(v) => v, Err(e) => 0 }|});

    test_case "traverse propagates Network effect" `Quick
      (should_have_effects
        (Effects.singleton Effects.Network)
        {|tool fetch: String -{Network}-> String;
          match traverse (tool fetch) ["a", "b"] {
            Ok(xs) => xs, Err(e) => []: String
          }|});

    test_case "multiple tools produce union of effects" `Quick
      (should_have_effects
        (Effects.of_list [Effects.Read; Effects.Write])
        {|tool query: String -{Read}-> Int;
          tool save: Int -{Write}-> Int;
          match exec tool query "x" {
            Ok(v) => match exec tool save v {
              Ok(r) => r,
              Err(e) => 0
            },
            Err(e) => 0
          }|});
  ]

(* Run all tests *)
let () =
  let open Alcotest in
  run "λ-Tool Paper Claims" [
    ("Figure 1", test_figure1);
    ("Guarantee 1: No Unhandled Errors", test_guarantee1);
    ("Guarantee 1b: Result Escape Routes", test_guarantee1_escapes);
    ("Guarantee 2: No Missing Fields", test_guarantee2);
    ("Guarantee 3: No Unsafe Retry", test_guarantee3);
    ("Guarantee 4: Termination", test_guarantee4);
    ("PTC Examples", test_ptc_examples);
    ("Edge Cases", test_edge_cases);
    ("Eval Correctness", test_eval);
  ]
