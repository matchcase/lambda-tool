(** Comprehensive property-based tests for λ-Tool theorems *)

open Lambda_tool

(* ============================================================================
   PART 1: Random Term Generators
   ============================================================================ *)

let loc = Syntax.dummy_loc

(* Generate valid identifier names — avoiding keywords *)
let gen_ident =
  let open QCheck.Gen in
  let first_char = oneof [return 'a'; return 'b'; return 'c'; return 'x'; return 'y'; return 'z'] in
  let rest = string_size ~gen:(oneof [return 'a'; return '1'; return '_']) (0 -- 3) in
  map2 (fun c s -> String.make 1 c ^ s) first_char rest

(* Arbitrary for identifiers *)
let arb_ident = QCheck.make gen_ident

(* Generate base types (non-arrow, non-result) *)
let gen_base_ty =
  QCheck.Gen.oneof [
    QCheck.Gen.return Syntax.TUnit;
    QCheck.Gen.return Syntax.TBool;
    QCheck.Gen.return Syntax.TInt;
    QCheck.Gen.return Syntax.TString;
  ]

(* Generate simple record types *)
let gen_record_ty =
  let open QCheck.Gen in
  let gen_field = map2 (fun name ty -> (name, ty)) gen_ident gen_base_ty in
  map (fun fields ->
    (* Deduplicate field names to avoid DuplicateField rejections *)
    let seen = Hashtbl.create 8 in
    let unique = List.filter (fun (name, _) ->
      if Hashtbl.mem seen name then false
      else (Hashtbl.replace seen name (); true)
    ) fields in
    let unique = match unique with [] -> [("x", Syntax.TInt)] | _ -> unique in
    let row = List.fold_right
      (fun (name, ty) acc -> Syntax.RExtend (name, ty, acc))
      unique Syntax.REmpty
    in
    Syntax.TRecord row
  ) (list_size (1 -- 3) gen_field)

(* Arbitrary for base types *)
let arb_base_ty = QCheck.make gen_base_ty

(* Generate effects *)
let gen_eff =
  let open QCheck.Gen in
  oneof [
    return Effects.empty;
    return (Effects.singleton Effects.Read);
    return (Effects.singleton Effects.Write);
    return (Effects.singleton Effects.Network);
    return (Effects.of_list [Effects.Read; Effects.Write]);
  ]

(* Generate types including TArrow and TResult *)
let rec gen_ty depth =
  let open QCheck.Gen in
  if depth <= 0 then gen_base_ty
  else
    oneof_weighted [
      (4, gen_base_ty);
      (2, gen_record_ty);
      (2, map (fun t -> Syntax.TList t) (gen_ty (depth - 1)));
      (1, map3 (fun a eff b -> Syntax.TArrow (a, eff, b))
            (gen_ty (depth - 1)) gen_eff (gen_ty (depth - 1)));
      (1, map2 (fun ok err -> Syntax.TResult (ok, err))
            (gen_ty (depth - 1)) (gen_ty (depth - 1)));
    ]

(* Generate a term of a specific type.
   env: list of (name, ty) bindings available.
   depth: controls nesting. fuel: prevents infinite recursion in generator. *)
let rec gen_term_of_type env ty depth fuel =
  let open QCheck.Gen in
  if fuel <= 0 then gen_literal_of_type ty
  else
    (* Possibly use a variable from the environment *)
    let var_gens = List.filter_map (fun (name, vty) ->
      if Syntax.equal_ty vty ty then Some (return (Syntax.Var (loc, name)))
      else None
    ) env in
    let core_gen = match ty with
    | Syntax.TUnit -> return (Syntax.Unit loc)
    | Syntax.TBool ->
      oneof_weighted [
        (3, map (fun b -> Syntax.Bool (loc, b)) bool);
        (1, (* if-expression returning Bool *)
          map3 (fun cond t e ->
            Syntax.If (loc, cond, t, e))
            (gen_term_of_type env Syntax.TBool (depth - 1) (fuel - 1))
            (gen_term_of_type env Syntax.TBool (depth - 1) (fuel - 1))
            (gen_term_of_type env Syntax.TBool (depth - 1) (fuel - 1)));
      ]
    | Syntax.TInt ->
      oneof_weighted [
        (3, map (fun n -> Syntax.Int (loc, n)) (0 -- 100));
        (1, (* let x = e in x *)
          gen_term_of_type env Syntax.TInt (depth - 1) (fuel - 1) >>= fun bound ->
          let name = "v" ^ string_of_int fuel in
          let env' = (name, Syntax.TInt) :: env in
          gen_term_of_type env' Syntax.TInt (depth - 1) (fuel - 1) >>= fun body ->
          return (Syntax.Let (loc, name, bound, body)));
        (1, (* arithmetic *)
          map2 (fun a b -> Syntax.BinOp (loc, a, Syntax.Add, b))
            (gen_term_of_type env Syntax.TInt (depth - 1) (fuel - 1))
            (gen_term_of_type env Syntax.TInt (depth - 1) (fuel - 1)));
        (1, (* fold: sum a list *)
          let fp = "fa" ^ string_of_int fuel in
          let xp = "fx" ^ string_of_int fuel in
          let func = Syntax.Lam (loc, fp, Syntax.TInt,
            Syntax.Lam (loc, xp, Syntax.TInt,
              Syntax.BinOp (loc, Syntax.Var (loc, fp), Syntax.Add, Syntax.Var (loc, xp)))) in
          let init = Syntax.Int (loc, 0) in
          map (fun lst -> Syntax.Fold (loc, func, init, lst))
            (gen_literal_of_type (Syntax.TList Syntax.TInt)));
      ]
    | Syntax.TString ->
      map (fun s -> Syntax.String (loc, s))
        (string_size ~gen:(oneof [return 'a'; return 'b'; return 'c']) (0 -- 5))
    | Syntax.TRecord row ->
      let fields = row_to_fields row in
      let gen_fields = List.map (fun (name, fty) ->
        map (fun t -> (name, t)) (gen_term_of_type env fty (depth - 1) (fuel - 1))
      ) fields in
      map (fun fs -> Syntax.Record (loc, fs)) (flatten_list gen_fields)
    | Syntax.TList elem_ty ->
      oneof_weighted [
        (2, return (Syntax.Nil (loc, elem_ty)));
        (2, map2 (fun h t -> Syntax.Cons (loc, h, t))
              (gen_term_of_type env elem_ty (depth - 1) (fuel - 1))
              (return (Syntax.Nil (loc, elem_ty))));
        (1, (* map identity over list *)
          let param = "m" ^ string_of_int fuel in
          let func = Syntax.Lam (loc, param, elem_ty, Syntax.Var (loc, param)) in
          map (fun lst -> Syntax.Map (loc, func, lst))
            (gen_term_of_type env (Syntax.TList elem_ty) (depth - 1) (fuel - 1)));
        (1, (* filter: always-true predicate *)
          let param = "fp" ^ string_of_int fuel in
          let pred = Syntax.Lam (loc, param, elem_ty, Syntax.Bool (loc, true)) in
          map (fun lst -> Syntax.Filter (loc, pred, lst))
            (gen_literal_of_type (Syntax.TList elem_ty)));
      ]
    | Syntax.TResult (ok_ty, err_ty) ->
      oneof [
        map (fun t -> Syntax.Ok (loc, t)) (gen_term_of_type env ok_ty (depth - 1) (fuel - 1));
        map (fun t -> Syntax.Err (loc, t)) (gen_term_of_type env err_ty (depth - 1) (fuel - 1));
      ]
    | Syntax.TArrow (arg_ty, _eff, ret_ty) ->
      let param = "p" ^ string_of_int fuel in
      let env' = (param, arg_ty) :: env in
      map (fun body -> Syntax.Lam (loc, param, arg_ty, body))
        (gen_term_of_type env' ret_ty (depth - 1) (fuel - 1))
    | Syntax.TLinear inner_ty ->
      gen_term_of_type env inner_ty depth fuel
    | Syntax.TVar _ ->
      return (Syntax.Unit loc)
    in
    (* Generic generators that work for any non-Result, non-arrow type.
       Only generated at sufficient depth/fuel to prevent blowup. *)
    let extra_gens = match ty with
      | Syntax.TResult _ | Syntax.TArrow _ | Syntax.TLinear _ | Syntax.TVar _ -> []
      | _ when depth <= 0 || fuel <= 2 -> []
      | _ ->
        [
          (1, (* App: (fn x: Int => body) arg *)
            let param = "ap" ^ string_of_int fuel in
            let env' = (param, Syntax.TInt) :: env in
            map2 (fun body arg ->
              Syntax.App (loc,
                Syntax.Lam (loc, param, Syntax.TInt, body), arg))
              (gen_term_of_type env' ty 0 (fuel - 2))
              (gen_literal_of_type Syntax.TInt));
          (1, (* Proj: {f = val}.f *)
            let fname = "pf" ^ string_of_int fuel in
            map (fun inner ->
              Syntax.Proj (loc,
                Syntax.Record (loc, [(fname, inner)]), fname))
              (gen_term_of_type env ty 0 (fuel - 2)));
        ]
    in
    let all_weighted = (4, core_gen) :: extra_gens in
    let combined = match var_gens with
      | [] -> oneof_weighted all_weighted
      | _ -> oneof_weighted ((1, oneof var_gens) :: all_weighted)
    in
    combined

and gen_literal_of_type ty =
  let open QCheck.Gen in
  match ty with
  | Syntax.TUnit -> return (Syntax.Unit loc)
  | Syntax.TBool -> map (fun b -> Syntax.Bool (loc, b)) bool
  | Syntax.TInt -> map (fun n -> Syntax.Int (loc, n)) (0 -- 100)
  | Syntax.TString -> return (Syntax.String (loc, "test"))
  | Syntax.TRecord row ->
    let fields = row_to_fields row in
    let gen_fields = List.map (fun (name, fty) ->
      map (fun t -> (name, t)) (gen_literal_of_type fty)
    ) fields in
    map (fun fs -> Syntax.Record (loc, fs)) (flatten_list gen_fields)
  | Syntax.TList elem_ty ->
    return (Syntax.Nil (loc, elem_ty))
  | Syntax.TResult (ok_ty, _) ->
    map (fun t -> Syntax.Ok (loc, t)) (gen_literal_of_type ok_ty)
  | Syntax.TArrow (arg_ty, _, ret_ty) ->
    map (fun body -> Syntax.Lam (loc, "x", arg_ty, body))
      (gen_literal_of_type ret_ty)
  | Syntax.TLinear inner_ty -> gen_literal_of_type inner_ty
  | Syntax.TVar _ -> return (Syntax.Unit loc)

and row_to_fields row =
  match row with
  | Syntax.REmpty -> []
  | Syntax.RExtend (name, ty, rest) -> (name, ty) :: row_to_fields rest
  | Syntax.RVar _ -> []

(* Generate a well-typed term that is NOT a Result at top level
   (since top-level Result is rejected by check_program) *)
let gen_well_typed_term =
  let open QCheck.Gen in
  gen_ty 2 >>= fun ty ->
  (* If we got a Result type, wrap it in a Match to handle it *)
  match ty with
  | Syntax.TResult (ok_ty, _err_ty) ->
    gen_term_of_type [] ty 2 6 >>= fun result_term ->
    (* Wrap: match <result> { Ok(x) => <ok_literal>, Err(e) => <ok_literal> } *)
    gen_literal_of_type ok_ty >>= fun ok_lit ->
    gen_literal_of_type ok_ty >>= fun err_lit ->
    let matched = Syntax.Match (loc, result_term,
      "ok_v", ok_lit, "err_v", err_lit) in
    return (matched, ok_ty)
  | _ ->
    gen_term_of_type [] ty 2 6 >>= fun term ->
    return (term, ty)

(* Generate a tool declaration *)
let gen_tool_decl =
  let open QCheck.Gen in
  gen_ident >>= fun name ->
  gen_base_ty >>= fun input_ty ->
  gen_base_ty >>= fun output_ty ->
  gen_eff >>= fun eff ->
  return {
    Syntax.tool_name = "tool_" ^ name;
    tool_loc = loc;
    input_ty;
    output_ty;
    tool_effect = eff;
  }

(* Generate a well-typed program, optionally with tool declarations *)
let gen_well_typed_program =
  let open QCheck.Gen in
  oneof_weighted [
    (3, (* Program without tools *)
      gen_well_typed_term >>= fun (term, ty) ->
      return ({ Syntax.tools = []; body = term }, ty));
    (2, (* Program with a tool + exec + match *)
      gen_tool_decl >>= fun decl ->
      gen_literal_of_type decl.input_ty >>= fun arg ->
      let exec = Syntax.Exec (loc,
        Syntax.Tool (loc, decl.tool_name), arg) in
      gen_literal_of_type decl.output_ty >>= fun ok_body ->
      gen_literal_of_type decl.output_ty >>= fun err_body ->
      let matched = Syntax.Match (loc, exec,
        "ok_r", ok_body, "err_r", err_body) in
      return ({ Syntax.tools = [decl]; body = matched }, decl.output_ty));
  ]

(* ============================================================================
   PART 2: Theorem 1 - No Unhandled Errors
   Result types must be pattern matched
   ============================================================================ *)

(* Test: well-typed terms with Result type at top level should be matched *)
let prop_result_must_be_matched =
  QCheck.Test.make
    ~name:"T1: unmatched Result at non-top-level fails typecheck"
    ~count:10000
    QCheck.(pair (int_small_corners ()) bool)
    (fun (n, use_ok) ->
      let result_term =
        if use_ok then Syntax.Ok (loc, Syntax.Int (loc, n))
        else Syntax.Err (loc, Syntax.String (loc, "error"))
      in
      (* Try to project from a Result -- should fail typecheck *)
      let bad_term = Syntax.Proj (loc, result_term, "field") in
      let prog = { Syntax.tools = []; body = bad_term } in
      match Typing.check_program prog with
      | Error _ -> true  (* Correctly rejected *)
      | Ok _ -> false)   (* Should have been rejected *)

(* Test: properly matched Results are accepted *)
let prop_matched_result_ok =
  QCheck.Test.make
    ~name:"T1: matched Result terms typecheck and evaluate"
    ~count:10000
    QCheck.nat_small
    (fun n ->
      let result_term = Syntax.Ok (loc, Syntax.Int (loc, n)) in
      let matched = Syntax.Match (loc, result_term,
        "x", Syntax.Var (loc, "x"),
        "e", Syntax.Int (loc, 0)
      ) in
      let prog = { Syntax.tools = []; body = matched } in
      match Typing.check_program prog with
      | Error _ -> false  (* Should typecheck *)
      | Ok _ ->
        match Eval.eval_with_fuel 100 [] [] matched with
        | Result.Ok (Eval.VInt m) -> m = n
        | _ -> false)

(* ============================================================================
   PART 3: Theorem 2 - No Missing Field Errors
   Row types ensure r.field only typechecks if field exists
   ============================================================================ *)

(* Test: accessing non-existent field fails typecheck *)
let prop_missing_field_rejected =
  QCheck.Test.make
    ~name:"T2: accessing non-existent field fails typecheck"
    ~count:10000
    QCheck.(pair arb_ident arb_ident)
    (fun (field1, field2) ->
      if field1 = field2 then true  (* Skip if same field *)
      else
        let record = Syntax.Record (loc, [(field1, Syntax.Int (loc, 42))]) in
        let bad_proj = Syntax.Proj (loc, record, field2) in
        let prog = { Syntax.tools = []; body = bad_proj } in
        match Typing.check_program prog with
        | Error errs ->
          (* Should be MissingField error *)
          List.exists (function
            | Typing.MissingField _ -> true
            | _ -> false
          ) errs
        | Ok _ -> false)  (* Should have been rejected *)

(* Test: accessing existing field succeeds *)
let prop_existing_field_ok =
  QCheck.Test.make
    ~name:"T2: accessing existing field succeeds"
    ~count:10000
    QCheck.(pair arb_ident nat_small)
    (fun (field, value) ->
      let record = Syntax.Record (loc, [(field, Syntax.Int (loc, value))]) in
      let proj = Syntax.Proj (loc, record, field) in
      let prog = { Syntax.tools = []; body = proj } in
      match Typing.check_program prog with
      | Error _ -> false  (* Should typecheck *)
      | Ok _ ->
        match Eval.eval_with_fuel 100 [] [] proj with
        | Result.Ok (Eval.VInt n) -> n = value
        | _ -> false)

(* Test: well-typed record projections never fail at runtime with MissingField *)
let prop_no_runtime_missing_field =
  QCheck.Test.make
    ~name:"T2: well-typed projections never fail with MissingField at runtime"
    ~count:10000
    QCheck.(triple arb_ident arb_ident nat_small)
    (fun (f1, f2, v) ->
      let fields = if f1 = f2 then [(f1, Syntax.Int (loc, v))]
                   else [(f1, Syntax.Int (loc, v)); (f2, Syntax.Bool (loc, true))] in
      let record = Syntax.Record (loc, fields) in
      let proj = Syntax.Proj (loc, record, f1) in
      let prog = { Syntax.tools = []; body = proj } in
      match Typing.check_program prog with
      | Error _ -> true  (* If typecheck fails, skip *)
      | Ok _ ->
        match Eval.eval_with_fuel 100 [] [] proj with
        | Result.Ok _ -> true
        | Result.Error (Eval.TypeErrorAtRuntime msg) ->
          not (String.sub msg 0 (min 13 (String.length msg)) = "missing field")
        | Result.Error _ -> true)

(* ============================================================================
   PART 4: Theorem 3 - No Unsafe Retry (Linear Types)
   Linear resources are consumed on use
   ============================================================================ *)

(* Test: using linear resource twice fails *)
let prop_double_use_rejected =
  QCheck.Test.make
    ~name:"T3: double use of linear variable detected"
    ~count:10000
    QCheck.nat_small
    (fun n ->
      let linear_val = Eval.VLinear (Eval.VInt n, ref false) in
      let env = [("x", linear_val)] in
      (* Access x twice *)
      let term = Syntax.Let (loc, "a", Syntax.Var (loc, "x"),
                   Syntax.Var (loc, "x")) in
      match Eval.eval_with_fuel 100 env [] term with
      | Result.Error (Eval.LinearAlreadyUsed _) -> true
      | _ -> false)

(* ============================================================================
   PART 5: Theorem 4 - Termination
   Only bounded iteration, no general recursion
   ============================================================================ *)

(* Test: map over finite list terminates *)
let prop_map_terminates =
  QCheck.Test.make
    ~name:"T4: map over finite list terminates"
    ~count:10000
    (QCheck.make QCheck.Gen.(list_size (0 -- 20) (0 -- 100)))
    (fun nums ->
      let list_term =
        List.fold_right (fun n acc ->
          Syntax.Cons (loc, Syntax.Int (loc, n), acc)
        ) nums (Syntax.Nil (loc, Syntax.TInt))
      in
      let func = Syntax.Lam (loc, "x", Syntax.TInt, Syntax.Var (loc, "x")) in
      let map_term = Syntax.Map (loc, func, list_term) in
      let prog = { Syntax.tools = []; body = map_term } in
      match Typing.check_program prog with
      | Error _ -> true
      | Ok _ ->
        match Eval.eval_with_fuel 10000 [] [] map_term with
        | Result.Ok (Eval.VList vs) -> List.length vs = List.length nums
        | Result.Error Eval.OutOfFuel -> false  (* Should not run out *)
        | _ -> false)

(* Test: fold over finite list terminates *)
let prop_fold_terminates =
  QCheck.Test.make
    ~name:"T4: fold over finite list terminates"
    ~count:10000
    (QCheck.make QCheck.Gen.(list_size (0 -- 20) (0 -- 100)))
    (fun nums ->
      let list_term =
        List.fold_right (fun n acc ->
          Syntax.Cons (loc, Syntax.Int (loc, n), acc)
        ) nums (Syntax.Nil (loc, Syntax.TInt))
      in
      let func = Syntax.Lam (loc, "acc", Syntax.TInt,
                   Syntax.Lam (loc, "x", Syntax.TInt,
                     Syntax.Var (loc, "acc"))) in
      let fold_term = Syntax.Fold (loc, func, Syntax.Int (loc, 0), list_term) in
      let prog = { Syntax.tools = []; body = fold_term } in
      match Typing.check_program prog with
      | Error _ -> true
      | Ok _ ->
        match Eval.eval_with_fuel 10000 [] [] fold_term with
        | Result.Ok (Eval.VInt 0) -> true
        | Result.Error Eval.OutOfFuel -> false
        | _ -> false)

(* Test: filter over finite list terminates *)
let prop_filter_terminates =
  QCheck.Test.make
    ~name:"T4: filter over finite list terminates"
    ~count:10000
    (QCheck.make QCheck.Gen.(list_size (0 -- 20) (0 -- 100)))
    (fun nums ->
      let list_term =
        List.fold_right (fun n acc ->
          Syntax.Cons (loc, Syntax.Int (loc, n), acc)
        ) nums (Syntax.Nil (loc, Syntax.TInt))
      in
      let pred = Syntax.Lam (loc, "x", Syntax.TInt, Syntax.Bool (loc, true)) in
      let filter_term = Syntax.Filter (loc, pred, list_term) in
      let prog = { Syntax.tools = []; body = filter_term } in
      match Typing.check_program prog with
      | Error _ -> true
      | Ok _ ->
        match Eval.eval_with_fuel 10000 [] [] filter_term with
        | Result.Ok (Eval.VList _) -> true
        | Result.Error Eval.OutOfFuel -> false
        | _ -> false)

(* Test: there's no way to write unbounded recursion *)
let prop_no_infinite_loop =
  QCheck.Test.make
    ~name:"T4: all well-typed terms terminate within fuel limit"
    ~count:10000
    (QCheck.make gen_well_typed_program)
    (fun (prog, _ty) ->
      match Typing.check_program prog with
      | Error _ -> true  (* Skip ill-typed *)
      | Ok _ ->
        match Eval.eval_with_fuel 100000 [] prog.tools prog.body with
        | Result.Ok _ -> true
        | Result.Error Eval.OutOfFuel -> false
        | Result.Error _ -> true)

(* ============================================================================
   PART 5b: Theorem 1 - Result escape routes rejected
   Varied structure: wrap in different contexts to test deeper
   ============================================================================ *)

(* Test: Result in equality is rejected — vary the Result type *)
let prop_result_equality_rejected =
  QCheck.Test.make
    ~name:"T1: Result in equality comparison is rejected"
    ~count:10000
    QCheck.(pair nat_small arb_base_ty)
    (fun (n, err_ty) ->
      let result_ty = Syntax.TResult (Syntax.TInt, err_ty) in
      let body = Syntax.BinOp (loc,
        Syntax.Var (loc, "r"), Syntax.Eq, Syntax.Var (loc, "r")) in
      let lam = Syntax.Lam (loc, "r", result_ty, body) in
      let app = Syntax.App (loc, lam, Syntax.Ok (loc, Syntax.Int (loc, n))) in
      let prog = { Syntax.tools = []; body = app } in
      match Typing.check_program prog with
      | Error _ -> true
      | Ok _ -> false)

(* Test: Result stored in record field is rejected — vary field name and value *)
let prop_result_in_record_rejected =
  QCheck.Test.make
    ~name:"T1: Result value in record field is rejected"
    ~count:10000
    QCheck.(pair arb_ident nat_small)
    (fun (field_name, n) ->
      let result_val = Syntax.Ok (loc, Syntax.Int (loc, n)) in
      let record = Syntax.Record (loc, [(field_name, result_val)]) in
      let prog = { Syntax.tools = []; body = record } in
      match Typing.check_program prog with
      | Error _ -> true
      | Ok _ -> false)

(* Test: Result stored in list is rejected — vary Ok/Err *)
let prop_result_in_list_rejected =
  QCheck.Test.make
    ~name:"T1: Result value in list element is rejected"
    ~count:10000
    QCheck.(pair nat_small bool)
    (fun (n, use_ok) ->
      let result_val =
        if use_ok then Syntax.Ok (loc, Syntax.Int (loc, n))
        else Syntax.Err (loc, Syntax.String (loc, "err"))
      in
      let nil_ty = Syntax.TResult (Syntax.TInt, Syntax.TString) in
      let list = Syntax.Cons (loc, result_val, Syntax.Nil (loc, nil_ty)) in
      let prog = { Syntax.tools = []; body = list } in
      match Typing.check_program prog with
      | Error _ -> true
      | Ok _ -> false)

(* Test: Result discarded in let binding rejected — vary the discard context *)
let prop_result_discarded_in_let =
  QCheck.Test.make
    ~name:"T1: Result discarded in let body is rejected"
    ~count:10000
    QCheck.(pair nat_small arb_base_ty)
    (fun (n, discard_ty) ->
      let result = Syntax.Ok (loc, Syntax.Int (loc, n)) in
      let discard = match discard_ty with
        | Syntax.TUnit -> Syntax.Unit loc
        | Syntax.TBool -> Syntax.Bool (loc, true)
        | Syntax.TInt -> Syntax.Int (loc, 0)
        | Syntax.TString -> Syntax.String (loc, "x")
        | _ -> Syntax.Int (loc, 0)
      in
      let term = Syntax.Let (loc, "r", result, discard) in
      let prog = { Syntax.tools = []; body = term } in
      match Typing.check_program prog with
      | Error _ -> true
      | Ok _ -> false)

(* Test: well-typed programs never have unmatched Result at top-level eval *)
let prop_no_unmatched_result_at_runtime =
  QCheck.Test.make
    ~name:"T1: well-typed programs never evaluate to VOk/VErr at top level"
    ~count:10000
    (QCheck.make gen_well_typed_program)
    (fun (prog, _ty) ->
      match Typing.check_program prog with
      | Error _ -> true  (* Skip ill-typed *)
      | Ok _ ->
        match Eval.eval_with_fuel 10000 [] prog.tools prog.body with
        | Result.Ok (Eval.VOk _) -> false   (* Should never happen *)
        | Result.Ok (Eval.VErr _) -> false   (* Should never happen *)
        | _ -> true)

(* ============================================================================
   PART 5c: Theorem 3 - Runtime linear enforcement
   ============================================================================ *)

(* Test: linear param works correctly end-to-end (typecheck + eval) *)
let prop_linear_single_use_e2e =
  QCheck.Test.make
    ~name:"T3: linear param used once evaluates correctly (end-to-end)"
    ~count:10000
    QCheck.nat_small
    (fun n ->
      (* (fn token: !Int => token) n should evaluate to VInt n *)
      let lam = Syntax.Lam (loc, "token", Syntax.TLinear Syntax.TInt,
                  Syntax.Var (loc, "token")) in
      let app = Syntax.App (loc, lam, Syntax.Int (loc, n)) in
      let prog = { Syntax.tools = []; body = app } in
      match Typing.check_program prog with
      | Error _ -> false  (* Should typecheck *)
      | Ok _ ->
        match Eval.eval_program prog with
        | Result.Ok (Eval.VInt m) -> m = n
        | _ -> false)

(* Test: linear param used in if-branches (context splitting) *)
let prop_linear_context_splitting =
  QCheck.Test.make
    ~name:"T3: linear in if-branches with context splitting"
    ~count:10000
    QCheck.(pair nat_small bool)
    (fun (n, cond) ->
      (* (fn token: !Int => if <cond> then token else token) n *)
      let lam = Syntax.Lam (loc, "token", Syntax.TLinear Syntax.TInt,
                  Syntax.If (loc, Syntax.Bool (loc, cond),
                    Syntax.Var (loc, "token"),
                    Syntax.Var (loc, "token"))) in
      let app = Syntax.App (loc, lam, Syntax.Int (loc, n)) in
      let prog = { Syntax.tools = []; body = app } in
      match Typing.check_program prog with
      | Error _ -> false  (* Should typecheck *)
      | Ok _ ->
        match Eval.eval_program prog with
        | Result.Ok (Eval.VInt m) -> m = n
        | _ -> false)

(* ============================================================================
   PART 5d: Arithmetic safety
   ============================================================================ *)

(* Test: division by zero doesn't crash (total function) *)
let prop_division_total =
  QCheck.Test.make
    ~name:"arithmetic: division by zero returns 0 (total function)"
    ~count:10000
    QCheck.(pair nat_small nat_small)
    (fun (a, b) ->
      let term = Syntax.BinOp (loc,
        Syntax.Int (loc, a), Syntax.Div, Syntax.Int (loc, b)) in
      let prog = { Syntax.tools = []; body = term } in
      match Typing.check_program prog with
      | Error _ -> false  (* Should always typecheck *)
      | Ok _ ->
        match Eval.eval_program prog with
        | Result.Ok (Eval.VInt result) ->
          if b = 0 then result = 0
          else result = a / b
        | _ -> false)

(* ============================================================================
   PART 6: Type Safety - Well-typed terms don't go wrong
   ============================================================================ *)

(* Test: well-typed terms evaluate without type errors *)
let prop_type_safety =
  QCheck.Test.make
    ~name:"type safety: well-typed terms don't produce TypeErrorAtRuntime"
    ~count:10000
    (QCheck.make gen_well_typed_program)
    (fun (prog, _ty) ->
      match Typing.check_program prog with
      | Error _ -> true  (* Skip ill-typed *)
      | Ok _ ->
        match Eval.eval_with_fuel 10000 [] prog.tools prog.body with
        | Result.Ok _ -> true
        | Result.Error (Eval.TypeErrorAtRuntime _) -> false  (* Should never happen *)
        | Result.Error _ -> true)  (* Other errors OK *)

(* Test: literals always evaluate safely *)
let prop_literals_safe =
  QCheck.Test.make
    ~name:"literals evaluate safely"
    ~count:10000
    QCheck.(oneof [
      always (Syntax.Unit loc);
      map (fun b -> Syntax.Bool (loc, b)) bool;
      map (fun n -> Syntax.Int (loc, n)) nat_small;
      map (fun s -> Syntax.String (loc, s)) (string_small);
    ])
    (fun term ->
      let prog = { Syntax.tools = []; body = term } in
      match Typing.check_program prog with
      | Error _ -> true
      | Ok _ ->
        match Eval.eval_with_fuel 100 [] [] term with
        | Result.Ok _ -> true
        | Result.Error Eval.OutOfFuel -> false
        | Result.Error _ -> false)

(* ============================================================================
   PART 7: Run All Tests
   ============================================================================ *)

let () =
  let open Alcotest in
  run "λ-Tool Theorems" [
    ("Theorem 1: No Unhandled Errors", [
      QCheck_alcotest.to_alcotest prop_result_must_be_matched;
      QCheck_alcotest.to_alcotest prop_matched_result_ok;
      QCheck_alcotest.to_alcotest prop_result_equality_rejected;
      QCheck_alcotest.to_alcotest prop_result_in_record_rejected;
      QCheck_alcotest.to_alcotest prop_result_in_list_rejected;
      QCheck_alcotest.to_alcotest prop_result_discarded_in_let;
      QCheck_alcotest.to_alcotest prop_no_unmatched_result_at_runtime;
    ]);
    ("Theorem 2: No Missing Field Errors", [
      QCheck_alcotest.to_alcotest prop_missing_field_rejected;
      QCheck_alcotest.to_alcotest prop_existing_field_ok;
      QCheck_alcotest.to_alcotest prop_no_runtime_missing_field;
    ]);
    ("Theorem 3: No Unsafe Retry (Linear Types)", [
      QCheck_alcotest.to_alcotest prop_double_use_rejected;
      QCheck_alcotest.to_alcotest prop_linear_single_use_e2e;
      QCheck_alcotest.to_alcotest prop_linear_context_splitting;
    ]);
    ("Theorem 4: Termination", [
      QCheck_alcotest.to_alcotest prop_map_terminates;
      QCheck_alcotest.to_alcotest prop_fold_terminates;
      QCheck_alcotest.to_alcotest prop_filter_terminates;
      QCheck_alcotest.to_alcotest prop_no_infinite_loop;
    ]);
    ("Type Safety", [
      QCheck_alcotest.to_alcotest prop_type_safety;
      QCheck_alcotest.to_alcotest prop_literals_safe;
      QCheck_alcotest.to_alcotest prop_division_total;
    ]);
  ]
