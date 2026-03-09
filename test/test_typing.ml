(** Unit tests for the λ-Tool type checker *)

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

(* Check that typecheck fails with a specific error constructor *)
let should_fail_with pred desc s () =
  match parse_and_check s with
  | Error (`Type errs) ->
    if List.exists pred errs then ()
    else
      let msg = String.concat "\n" (List.map Typing.format_error errs) in
      Alcotest.fail ("Expected " ^ desc ^ " but got:\n" ^ msg)
  | Error (`Parse e) -> Alcotest.fail ("Parse error: " ^ e)
  | Ok (ty, _) ->
    Alcotest.fail ("Expected " ^ desc ^ " but got: " ^ Syntax.show_ty ty)

let is_effect_violation = function
  | Typing.EffectViolation _ -> true | _ -> false

let is_unhandled_result = function
  | Typing.UnhandledResult _ -> true | _ -> false

let is_missing_field = function
  | Typing.MissingField _ -> true | _ -> false

let is_type_mismatch = function
  | Typing.TypeMismatch _ -> true | _ -> false

let is_unbound_variable = function
  | Typing.UnboundVariable _ -> true | _ -> false

let is_unbound_tool = function
  | Typing.UnboundTool _ -> true | _ -> false

let is_duplicate_field = function
  | Typing.DuplicateField _ -> true | _ -> false

let is_duplicate_tool = function
  | Typing.DuplicateTool _ -> true | _ -> false

let is_not_a_record = function
  | Typing.NotARecord _ -> true | _ -> false

let is_not_a_function = function
  | Typing.NotAFunction _ -> true | _ -> false

let is_not_a_list = function
  | Typing.NotAList _ -> true | _ -> false

let is_not_a_result = function
  | Typing.NotAResult _ -> true | _ -> false

let is_row_unification_failed = function
  | Typing.RowUnificationFailed _ -> true | _ -> false

let is_linearity_violation = function
  | Typing.LinearityViolation _ -> true | _ -> false

let is_unused_linear = function
  | Typing.UnusedLinear _ -> true | _ -> false

(* Test cases *)

(* Basic expressions type check *)
let test_literals =
  let open Alcotest in
  [
    test_case "unit" `Quick (should_typecheck "()");
    test_case "bool true" `Quick (should_typecheck "true");
    test_case "bool false" `Quick (should_typecheck "false");
    test_case "int" `Quick (should_typecheck "42");
    test_case "string" `Quick (should_typecheck "\"hello\"");
  ]

(* Lambda and application *)
let test_functions =
  let open Alcotest in
  [
    test_case "identity" `Quick
      (should_typecheck "fn x: Int => x");
    test_case "const" `Quick
      (should_typecheck "fn x: Int => fn y: Bool => x");
    test_case "application" `Quick
      (should_typecheck "(fn x: Int => x) 42");
  ]

(* Let bindings *)
let test_let =
  let open Alcotest in
  [
    test_case "let simple" `Quick
      (should_typecheck "let x = 42 in x");
    test_case "let nested" `Quick
      (should_typecheck "let x = 42 in let y = true in x");
  ]

(* Records and projections *)
let test_records =
  let open Alcotest in
  [
    test_case "empty record" `Quick
      (should_typecheck "{}");
    test_case "simple record" `Quick
      (should_typecheck "{name = \"alice\", age = 30}");
    test_case "field projection" `Quick
      (should_typecheck "{name = \"alice\"}.name");
    test_case "missing field fails" `Quick
      (should_fail_with is_missing_field "MissingField" "{name = \"alice\"}.age");
  ]

(* Result types - mandatory handling *)
let test_results =
  let open Alcotest in
  [
    test_case "Ok construction" `Quick
      (should_typecheck "match Ok 42 { Ok(x) => x, Err(e) => 0 }");
    test_case "Err construction" `Quick
      (should_typecheck "match Err \"error\" { Ok(x) => x, Err(e) => 0 }");
    test_case "unhandled Ok rejected" `Quick
      (should_fail_with is_unhandled_result "UnhandledResult" "Ok 42");
    test_case "unhandled Err rejected" `Quick
      (should_fail_with is_unhandled_result "UnhandledResult" "Err \"error\"");
    test_case "match both branches" `Quick
      (should_typecheck
        "match Ok 42 { Ok(x) => x, Err(e) => 0 }");
    test_case "match preserves type" `Quick
      (should_typecheck
        "match Err \"oops\" { Ok(x) => x, Err(e) => 0 }");
  ]

(* Lists and bounded iteration *)
let test_lists =
  let open Alcotest in
  [
    test_case "empty list" `Quick
      (should_typecheck "[]: Int");
    test_case "cons" `Quick
      (should_typecheck "[1 | []: Int]");
    test_case "list literal" `Quick
      (should_typecheck "[1, 2, 3]");
    test_case "map" `Quick
      (should_typecheck "map (fn x: Int => x) [1, 2, 3]");
    test_case "filter" `Quick
      (should_typecheck "filter (fn x: Int => true) [1, 2, 3]");
    test_case "fold" `Quick
      (should_typecheck "fold (fn acc: Int => fn x: Int => acc) 0 [1, 2, 3]");
  ]

(* Tools *)
let test_tools =
  let open Alcotest in
  [
    test_case "tool declaration and use" `Quick
      (should_typecheck
        "tool query: String -{Read}-> {rows: Int};\n\
         match exec tool query \"SELECT 1\" { Ok(r) => r.rows, Err(e) => 0 }");
    test_case "unhandled tool result rejected" `Quick
      (should_fail_with is_unhandled_result "UnhandledResult"
        "tool query: String -{Read}-> {rows: Int};\n\
         exec tool query \"SELECT 1\"");
    test_case "tool returns Result" `Quick
      (should_typecheck
        "tool query: String -{Read}-> {rows: Int};\n\
         match exec tool query \"SELECT 1\" { Ok(r) => r.rows, Err(e) => 0 }");
  ]

(* Traverse - effectful iteration *)
let test_traverse =
  let open Alcotest in
  [
    test_case "traverse success" `Quick
      (should_typecheck
        "tool fetch: String -{Network}-> String;\n\
         match traverse (tool fetch) [\"a\", \"b\"] { Ok(xs) => xs, Err(e) => []: String }");
    test_case "unhandled traverse rejected" `Quick
      (should_fail_with is_unhandled_result "UnhandledResult"
        "tool fetch: String -{Network}-> String;\n\
         traverse (tool fetch) [\"a\", \"b\"]");
  ]

(* Binary operations *)
let test_binop =
  let open Alcotest in
  [
    test_case "int addition" `Quick
      (should_typecheck "1 + 2");
    test_case "int multiplication" `Quick
      (should_typecheck "3 * 4");
    test_case "int division" `Quick
      (should_typecheck "10 / 2");
    test_case "int comparison lt" `Quick
      (should_typecheck "1 < 2");
    test_case "int comparison ge" `Quick
      (should_typecheck "5 >= 3");
    test_case "equality" `Quick
      (should_typecheck "1 == 2");
    test_case "inequality" `Quick
      (should_typecheck "\"a\" != \"b\"");
    test_case "logical and" `Quick
      (should_typecheck "true && false");
    test_case "logical or" `Quick
      (should_typecheck "true || false");
    test_case "add non-int fails" `Quick
      (should_fail_with is_type_mismatch "TypeMismatch" "\"a\" + \"b\"");
    test_case "lt non-int fails" `Quick
      (should_fail_with is_type_mismatch "TypeMismatch" "\"a\" < \"b\"");
    test_case "and non-bool fails" `Quick
      (should_fail_with is_type_mismatch "TypeMismatch" "1 && 2");
    test_case "nested arithmetic" `Quick
      (should_typecheck "(1 + 2) * 3");
    test_case "comparison in let" `Quick
      (should_typecheck "let x = 5 in x > 3");
  ]

(* Conditionals *)
let test_if =
  let open Alcotest in
  [
    test_case "simple if" `Quick
      (should_typecheck "if true then 1 else 2");
    test_case "if with comparison" `Quick
      (should_typecheck "let x = 5 in if x > 3 then \"big\" else \"small\"");
    test_case "if with record projection" `Quick
      (should_typecheck
        "let r = {score = 10, active = true} in \
         if r.active then r.score else 0");
    test_case "if non-bool condition fails" `Quick
      (should_fail_with is_type_mismatch "TypeMismatch" "if 1 then 2 else 3");
    test_case "if branch type mismatch fails" `Quick
      (should_fail_with is_type_mismatch "TypeMismatch" "if true then 1 else \"no\"");
    test_case "if in fold" `Quick
      (should_typecheck
        "fold (fn acc: Int => fn x: Int => if x > acc then x else acc) 0 [1, 5, 3]");
  ]

(* Effects *)
let test_effects =
  let open Alcotest in
  [
    test_case "effectful fold function rejected" `Quick
      (should_fail_with is_effect_violation "EffectViolation"
        "tool fetch: Int -{Network}-> Int;\n\
         fold (fn acc: Int => fn x: Int => \
           match exec tool fetch x { Ok(v) => acc, Err(e) => acc }) 0 [1, 2]");
    test_case "pure fold function accepted" `Quick
      (should_typecheck
        "fold (fn acc: Int => fn x: Int => acc) 0 [1, 2]");

    (* Read effect enforcement: fold requires pure callbacks *)
    test_case "Read tool in fold callback rejected" `Quick
      (should_fail_with is_effect_violation "EffectViolation"
        "tool query: String -{Read}-> Int;\n\
         fold (fn acc: Int => fn x: String => \
           match exec tool query x { Ok(v) => acc, Err(e) => acc }) 0 [\"a\"]");

    (* Write effect enforcement *)
    test_case "Write tool in Read-only arrow rejected" `Quick
      (should_fail_with is_effect_violation "EffectViolation"
        "tool save: Int -{Write}-> Int;\n\
         (fn f: Int -{Read}-> Int => 0) (fn x: Int => match exec tool save x \
           { Ok(v) => v, Err(e) => 0 })");

    (* Network effect enforcement *)
    test_case "Network tool requires Network effect" `Quick
      (should_typecheck
        "tool fetch: String -{Network}-> String;\n\
         match exec tool fetch \"url\" { Ok(s) => s, Err(e) => \"\" }");

    (* Pure arrow syntax *)
    test_case "Pure arrow is empty effect set" `Quick
      (should_typecheck
        "(fn f: Int -{Pure}-> Int => f 1) (fn x: Int => x)");

    (* Empty effect set arrow *)
    test_case "Empty effect set arrow" `Quick
      (should_typecheck
        "(fn f: Int -{}-> Int => f 1) (fn x: Int => x)");

    (* Effect propagation through exec *)
    test_case "exec propagates tool effects" `Quick
      (should_typecheck
        "tool query: String -{Read}-> Int;\n\
         match exec tool query \"x\" { Ok(v) => v, Err(e) => 0 }");

    (* Multiple effects *)
    test_case "tool with multiple effects accepted" `Quick
      (should_typecheck
        "tool rpc: String -{Read, Network}-> String;\n\
         match exec tool rpc \"call\" { Ok(s) => s, Err(e) => \"\" }");

    (* Effect bypass via pre-bound variable — critical soundness test *)
    test_case "effectful pre-bound fold callback rejected" `Quick
      (should_fail_with is_effect_violation "EffectViolation"
        "tool query: String -{Read}-> Int;\n\
         let f = fn acc: Int => fn x: Int => \
           match exec tool query \"x\" { Ok(v) => acc + v, Err(e) => acc } in \
         fold f 0 [1, 2]");

    test_case "effectful var passed as pure arrow rejected" `Quick
      (should_fail_with is_effect_violation "EffectViolation"
        "tool query: String -{Read}-> Int;\n\
         let g = fn x: Int => match exec tool query \"x\" { Ok(v) => v, Err(e) => 0 } in \
         (fn f: Int -{Pure}-> Int => f 1) g");

    test_case "pure pre-bound fold callback accepted" `Quick
      (should_typecheck
        "let f = fn acc: Int => fn x: Int => acc + x in \
         fold f 0 [1, 2, 3]");

    (* map/filter purity enforcement *)
    test_case "effectful map callback rejected (inline)" `Quick
      (should_fail_with is_effect_violation "EffectViolation"
        "tool fetch: Int -{Read}-> Int;\n\
         map (fn x: Int => match exec tool fetch x { Ok(v) => v, Err(e) => 0 }) [1, 2]");

    test_case "effectful map callback rejected (pre-bound)" `Quick
      (should_fail_with is_effect_violation "EffectViolation"
        "tool fetch: Int -{Read}-> Int;\n\
         let f = fn x: Int => match exec tool fetch x { Ok(v) => v, Err(e) => 0 } in \
         map f [1, 2]");

    test_case "effectful filter predicate rejected (inline)" `Quick
      (should_fail_with is_effect_violation "EffectViolation"
        "tool check: Int -{Read}-> Bool;\n\
         filter (fn x: Int => match exec tool check x { Ok(v) => v, Err(e) => false }) [1, 2]");

    test_case "effectful filter predicate rejected (pre-bound)" `Quick
      (should_fail_with is_effect_violation "EffectViolation"
        "tool check: Int -{Read}-> Bool;\n\
         let p = fn x: Int => match exec tool check x { Ok(v) => v, Err(e) => false } in \
         filter p [1, 2]");

    test_case "pure map callback accepted" `Quick
      (should_typecheck "map (fn x: Int => x + 1) [1, 2, 3]");

    test_case "pure filter predicate accepted" `Quick
      (should_typecheck "filter (fn x: Int => x > 2) [1, 2, 3]");
  ]

(* Error variants — ensure every type_error variant is triggered *)
let test_error_variants =
  let open Alcotest in
  [
    test_case "UnboundVariable" `Quick
      (should_fail_with is_unbound_variable "UnboundVariable" "x");

    test_case "UnboundTool" `Quick
      (should_fail_with is_unbound_tool "UnboundTool"
        "exec tool nonexistent 42");

    test_case "DuplicateField in record" `Quick
      (should_fail_with is_duplicate_field "DuplicateField"
        "{name = 1, name = 2}");

    test_case "DuplicateTool in tool names" `Quick
      (should_fail_with is_duplicate_tool "DuplicateTool"
        "tool f: Int -{Read}-> Int;\n\
         tool f: Int -{Write}-> Int;\n\
         42");

    test_case "NotARecord: proj from int" `Quick
      (should_fail_with is_not_a_record "NotARecord" "42.name");

    test_case "NotARecord: proj from string" `Quick
      (should_fail_with is_not_a_record "NotARecord" "\"hello\".len");

    test_case "NotAFunction: apply int" `Quick
      (should_fail_with is_not_a_function "NotAFunction" "42 1");

    test_case "NotAFunction: exec non-function" `Quick
      (should_fail_with is_not_a_function "NotAFunction" "exec 42 1");

    test_case "NotAList: fold on int" `Quick
      (should_fail_with is_not_a_list "NotAList"
        "fold (fn acc: Int => fn x: Int => acc) 0 42");

    test_case "NotAResult: match on int" `Quick
      (should_fail_with is_not_a_result "NotAResult"
        "match 42 { Ok(x) => x, Err(e) => 0 }");

    test_case "NotAResult: traverse non-Result function" `Quick
      (should_fail_with is_not_a_result "NotAResult"
        "traverse (fn x: Int => x) [1, 2]");

    test_case "LinearityViolation: double use" `Quick
      (should_fail_with is_linearity_violation "LinearityViolation"
        "fn token: !Int => let x = token in let y = token in x");

    test_case "UnusedLinear: unused param" `Quick
      (should_fail_with is_unused_linear "UnusedLinear"
        "fn token: !Int => 42");

    test_case "filter predicate non-Bool rejected" `Quick
      (should_fail_with is_type_mismatch "TypeMismatch"
        "filter (fn x: Int => 42) [1, 2, 3]");

    test_case "RowUnificationFailed: incompatible records" `Quick
      (should_fail_with is_row_unification_failed "RowUnificationFailed"
        "(fn f: {a: Int} -> Int => f {b = 1}) (fn r: {a: Int} => r.a)");

    test_case "OccursCheck: infinite type" `Quick
      (fun () ->
        (* Construct directly: fn x: a -> a => x applied to itself
           The App rule infers x: a -> a, then applies x to x,
           which unifies (a -> a) with a, triggering occurs check *)
        let loc = Syntax.dummy_loc in
        let ty_a = Syntax.TVar "a" in
        let arrow_a = Syntax.TArrow (ty_a, Effects.empty, ty_a) in
        let body = Syntax.App (loc,
          Syntax.Var (loc, "x"), Syntax.Var (loc, "x")) in
        let lam = Syntax.Lam (loc, "x", arrow_a, body) in
        let prog = { Syntax.tools = []; body = lam } in
        match Typing.check_program prog with
        | Error errs ->
          if List.exists (function Typing.OccursCheck _ -> true | _ -> false) errs then ()
          else
            let msg = String.concat "\n" (List.map Typing.format_error errs) in
            Alcotest.fail ("Expected OccursCheck but got:\n" ^ msg)
        | Ok (ty, _) ->
          Alcotest.fail ("Expected OccursCheck but got: " ^ Syntax.show_ty ty));
  ]

(* Run all tests *)
let () =
  let open Alcotest in
  run "λ-Tool Type Checker" [
    ("literals", test_literals);
    ("functions", test_functions);
    ("let", test_let);
    ("records", test_records);
    ("results", test_results);
    ("lists", test_lists);
    ("tools", test_tools);
    ("traverse", test_traverse);
    ("binop", test_binop);
    ("if", test_if);
    ("effects", test_effects);
    ("error variants", test_error_variants);
  ]
