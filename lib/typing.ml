(** Bidirectional type checker for λ-Tool

    Checking mode pushes expected types into lambdas and nil literals,
    and enforces effect subset constraints on arrow types. *)

open Syntax

(* Result monad binding operator *)
let (let*) = Result.bind

type type_error =
  | UnboundVariable of { loc : loc; name : string }
  | UnboundTool of { loc : loc; name : string }
  | TypeMismatch of { loc : loc; expected : ty; actual : ty }
  | MissingField of { loc : loc; record_ty : ty; field : string }
  | DuplicateField of { loc : loc; field : string }
  | DuplicateTool of { loc : loc; name : string }
  | NotARecord of { loc : loc; actual : ty }
  | NotAFunction of { loc : loc; actual : ty }
  | NotAList of { loc : loc; actual : ty }
  | NotAResult of { loc : loc; actual : ty }
  | UnhandledResult of { loc : loc; result_ty : ty }
  | LinearityViolation of { loc : loc; var : string; reason : string }
  | UnusedLinear of { loc : loc; vars : string list }
  | EffectViolation of { loc : loc; allowed : Effects.t; actual : Effects.t }
  | RowUnificationFailed of { loc : loc; row1 : row; row2 : row }
  | OccursCheck of { loc : loc; var : string; ty : ty }
[@@deriving show]

let pp_error fmt err =
  let loc_str loc =
    Printf.sprintf "line %d, col %d" loc.start_line loc.start_col
  in
  match err with
  | UnboundVariable { loc; name } ->
    Format.fprintf fmt "Unbound variable '%s' at %s" name (loc_str loc)
  | UnboundTool { loc; name } ->
    Format.fprintf fmt "Unknown tool '%s' at %s" name (loc_str loc)
  | TypeMismatch { loc; expected; actual } ->
    Format.fprintf fmt "Type mismatch at %s: expected %s, got %s"
      (loc_str loc) (pretty_ty expected) (pretty_ty actual)
  | MissingField { loc; record_ty; field } ->
    Format.fprintf fmt "Field '%s' not found in record type %s at %s"
      field (pretty_ty record_ty) (loc_str loc)
  | DuplicateField { loc; field } ->
    Format.fprintf fmt "Duplicate field '%s' in record at %s" field (loc_str loc)
  | DuplicateTool { loc; name } ->
    Format.fprintf fmt "Duplicate tool declaration '%s' at %s" name (loc_str loc)
  | NotARecord { loc; actual } ->
    Format.fprintf fmt "Expected record type but got %s at %s"
      (pretty_ty actual) (loc_str loc)
  | NotAFunction { loc; actual } ->
    Format.fprintf fmt "Expected function type but got %s at %s"
      (pretty_ty actual) (loc_str loc)
  | NotAList { loc; actual } ->
    Format.fprintf fmt "Expected list type but got %s at %s"
      (pretty_ty actual) (loc_str loc)
  | NotAResult { loc; actual } ->
    Format.fprintf fmt "Expected Result type but got %s at %s"
      (pretty_ty actual) (loc_str loc)
  | UnhandledResult { loc; result_ty } ->
    Format.fprintf fmt "Unhandled Result type %s at %s - must pattern match"
      (pretty_ty result_ty) (loc_str loc)
  | LinearityViolation { loc; var; reason } ->
    Format.fprintf fmt "Linearity violation for '%s' at %s: %s"
      var (loc_str loc) reason
  | UnusedLinear { loc; vars } ->
    Format.fprintf fmt "Unused linear variable(s) at %s: %s"
      (loc_str loc) (String.concat ", " vars)
  | EffectViolation { loc; allowed; actual } ->
    Format.fprintf fmt "Effect violation at %s: allowed %s but got %s"
      (loc_str loc) (pretty_effs allowed) (pretty_effs actual)
  | RowUnificationFailed { loc; row1; row2 } ->
    Format.fprintf fmt "Cannot unify row types {%s} and {%s} at %s"
      (pretty_row row1) (pretty_row row2) (loc_str loc)
  | OccursCheck { loc; var; ty } ->
    Format.fprintf fmt "Occurs check failed: '%s appears in %s at %s"
      var (pretty_ty ty) (loc_str loc)

let format_error err =
  Format.asprintf "%a" pp_error err

(* Row type operations *)

let rec row_field_type field = function
  | REmpty -> None
  | RExtend (f, ty, rest) ->
    if f = field then Some ty else row_field_type field rest
  | RVar _ -> None

(* Effect operations *)

(* Type unification *)

let rec occurs var = function
  | TUnit | TBool | TInt | TString -> false
  | TVar v -> v = var
  | TRecord row -> occurs_row var row
  | TList t -> occurs var t
  | TResult (ok, err) -> occurs var ok || occurs var err
  | TArrow (t1, _, t2) -> occurs var t1 || occurs var t2
  | TLinear t -> occurs var t

and occurs_row var = function
  | REmpty -> false
  | RExtend (_, ty, rest) -> occurs var ty || occurs_row var rest
  | RVar _ -> false

(* Occurs check for row variables in rows.
   Checks field types defensively even though row variables and type
   variables currently occupy separate namespaces. *)
let rec occurs_in_row var = function
  | REmpty -> false
  | RExtend (_, ty, rest) -> occurs_in_row_ty var ty || occurs_in_row var rest
  | RVar v -> v = var

and occurs_in_row_ty var = function
  | TUnit | TBool | TInt | TString | TVar _ -> false
  | TRecord row -> occurs_in_row var row
  | TList t | TLinear t -> occurs_in_row_ty var t
  | TResult (ok, err) -> occurs_in_row_ty var ok || occurs_in_row_ty var err
  | TArrow (t1, _, t2) -> occurs_in_row_ty var t1 || occurs_in_row_ty var t2

(* Mutable substitution for unification *)
let subst : (string, ty) Hashtbl.t = Hashtbl.create 16
let row_subst : (string, row) Hashtbl.t = Hashtbl.create 16

let reset_subst () =
  Hashtbl.clear subst;
  Hashtbl.clear row_subst

(* Fresh variable counter *)
let var_counter = ref 0
let fresh_var () =
  let n = !var_counter in
  var_counter := n + 1;
  Printf.sprintf "_t%d" n

let rec apply_subst = function
  | TUnit -> TUnit
  | TBool -> TBool
  | TInt -> TInt
  | TString -> TString
  | TVar v ->
    (match Hashtbl.find_opt subst v with
     | Some ty -> apply_subst ty
     | None -> TVar v)
  | TRecord row -> TRecord (apply_subst_row row)
  | TList t -> TList (apply_subst t)
  | TResult (ok, err) -> TResult (apply_subst ok, apply_subst err)
  | TArrow (t1, eff, t2) -> TArrow (apply_subst t1, eff, apply_subst t2)
  | TLinear t -> TLinear (apply_subst t)

and apply_subst_row = function
  | REmpty -> REmpty
  | RExtend (f, ty, rest) -> RExtend (f, apply_subst ty, apply_subst_row rest)
  | RVar v ->
    (match Hashtbl.find_opt row_subst v with
     | Some r -> apply_subst_row r
     | None -> RVar v)

let rec unify loc t1 t2 =
  let t1 = apply_subst t1 in
  let t2 = apply_subst t2 in
  match t1, t2 with
  | TUnit, TUnit | TBool, TBool | TInt, TInt | TString, TString -> Result.Ok ()
  | TVar v1, TVar v2 when v1 = v2 -> Result.Ok ()
  | TVar v, ty | ty, TVar v ->
    if occurs v ty then
      Error (OccursCheck { loc; var = v; ty })
    else begin
      Hashtbl.replace subst v ty;
      Ok ()
    end
  | TRecord r1, TRecord r2 -> unify_rows loc r1 r2
  | TList t1, TList t2 -> unify loc t1 t2
  | TResult (ok1, err1), TResult (ok2, err2) ->
    let* () = unify loc ok1 ok2 in
    unify loc err1 err2
  | TArrow (a1, _, b1), TArrow (a2, _, b2) ->
    (* Note: we don't unify effects here, they're checked separately *)
    let* () = unify loc a1 a2 in
    unify loc b1 b2
  | TLinear t1, TLinear t2 -> unify loc t1 t2
  | _ -> Result.Error (TypeMismatch { loc; expected = t1; actual = t2 })

and unify_rows loc r1 r2 =
  let r1 = apply_subst_row r1 in
  let r2 = apply_subst_row r2 in
  match r1, r2 with
  | REmpty, REmpty -> Result.Ok ()
  | RVar v1, RVar v2 when v1 = v2 -> Result.Ok ()
  | RVar v, row | row, RVar v ->
    if occurs_in_row v row then
      Result.Error (RowUnificationFailed { loc; row1 = r1; row2 = r2 })
    else begin
      Hashtbl.replace row_subst v row;
      Ok ()
    end
  | RExtend (f1, ty1, rest1), RExtend (f2, ty2, rest2) when f1 = f2 ->
    let* () = unify loc ty1 ty2 in
    unify_rows loc rest1 rest2
  | RExtend (f1, ty1, rest1), r2 ->
    (* Try to find f1 in r2 *)
    (match find_and_remove_field f1 r2 with
     | Some (ty2, rest2) ->
       let* () = unify loc ty1 ty2 in
       unify_rows loc rest1 rest2
     | None -> Result.Error (RowUnificationFailed { loc; row1 = r1; row2 = r2 }))
  | _, _ -> Result.Error (RowUnificationFailed { loc; row1 = r1; row2 = r2 })

and find_and_remove_field field = function
  | REmpty -> None
  | RVar _ -> None
  | RExtend (f, ty, rest) ->
    if f = field then Some (ty, rest)
    else
      match find_and_remove_field field rest with
      | Some (ty', rest') -> Some (ty', RExtend (f, ty, rest'))
      | None -> None

(* Bidirectional type checker *)

let rec infer ctx term : (ty * Effects.t, type_error) result =
  match term with
  | Unit _ -> Result.Ok (TUnit, Effects.empty)
  | Bool _ -> Result.Ok (TBool, Effects.empty)
  | Int _ -> Result.Ok (TInt, Effects.empty)
  | String _ -> Result.Ok (TString, Effects.empty)

  | Var (loc, name) ->
    (match Context.lookup name ctx with
     | None -> Result.Error (UnboundVariable { loc; name })
     | Some ty ->
       (* Linearity is enforced in Lam via count_linear_uses with context splitting *)
       Result.Ok (ty, Effects.empty))

  | Lam (loc, param, param_ty, body) ->
    (* Apply substitution: param_ty may contain TVars from prior unification *)
    let param_ty = apply_subst param_ty in
    (* If param has linear type !T, track it as linear in context *)
    let ctx' = match param_ty with
      | TLinear inner -> Context.add param inner ctx
      | _ -> Context.add param param_ty ctx
    in
    let* (body_ty, body_eff) = infer ctx' body in
    (* Guarantee 1: Result-typed parameters must not be silently discarded *)
    let* () = match param_ty with
      | TResult _ ->
        if not (Syntax.result_is_consumed param body) then
          Result.Error (UnhandledResult { loc; result_ty = param_ty })
        else Ok ()
      | _ -> Ok ()
    in
    (* Check linear parameters: must be used exactly once with context splitting *)
    (match param_ty with
     | TLinear _ ->
       (match Syntax.count_linear_uses param body with
        | Error reason ->
          Result.Error (LinearityViolation { loc; var = param; reason })
        | Ok 0 ->
          Result.Error (UnusedLinear { loc; vars = [param] })
        | Ok 1 ->
          Ok (TArrow (param_ty, body_eff, body_ty), Effects.empty)
        | Ok n ->
          Result.Error (LinearityViolation { loc; var = param;
            reason = Printf.sprintf "used %d times (must be exactly once)" n }))
     | _ -> Ok (TArrow (param_ty, body_eff, body_ty), Effects.empty))

  | App (loc, func, arg) ->
    let* (func_ty, func_eff) = infer ctx func in
    let func_ty = apply_subst func_ty in
    check_application ctx loc func_ty func_eff arg

  | Let (loc, name, bound, body) ->
    let* (bound_ty, bound_eff) = infer ctx bound in
    let bound_ty_resolved = apply_subst bound_ty in
    (* Guarantee 1: Result values must not be silently discarded *)
    (match bound_ty_resolved with
     | TResult _ ->
       if not (Syntax.result_is_consumed name body) then
         Result.Error (UnhandledResult { loc; result_ty = bound_ty_resolved })
       else begin
         let ctx' = Context.add name bound_ty ctx in
         let* (body_ty, body_eff) = infer ctx' body in
         Ok (body_ty, Effects.union bound_eff body_eff)
       end
     | _ ->
       let ctx' = Context.add name bound_ty ctx in
       let* (body_ty, body_eff) = infer ctx' body in
       Ok (body_ty, Effects.union bound_eff body_eff))

  | Tool (loc, name) ->
    (match Context.lookup_tool name ctx with
     | None -> Result.Error (UnboundTool { loc; name })
     | Some decl ->
       (* Tool type: input -{effect}-> Result⟨output, String⟩ *)
       let result_ty = TResult (decl.output_ty, TString) in
       let tool_ty = TArrow (decl.input_ty, decl.tool_effect, result_ty) in
       Ok (tool_ty, Effects.empty))

  | Exec (loc, tool_term, arg) ->
    let* (tool_ty, tool_eff) = infer ctx tool_term in
    let tool_ty = apply_subst tool_ty in
    check_application ctx loc tool_ty tool_eff arg

  | Ok (_loc, inner) ->
    let* (inner_ty, eff) = infer ctx inner in
    (* We need to infer the error type - use a fresh type variable *)
    let err_var = TVar (fresh_var ()) in
    Result.Ok (TResult (inner_ty, err_var), eff)

  | Err (_loc, inner) ->
    let* (inner_ty, eff) = infer ctx inner in
    let ok_var = TVar (fresh_var ()) in
    Ok (TResult (ok_var, inner_ty), eff)

  | Match (loc, scrutinee, ok_var, ok_branch, err_var, err_branch) ->
    let* (scrut_ty, scrut_eff) = infer ctx scrutinee in
    let scrut_ty = apply_subst scrut_ty in
    (match scrut_ty with
     | TResult (ok_ty, err_ty) ->
       (* Check ok branch *)
       let ctx_ok = Context.add ok_var ok_ty ctx in
       let* (ok_branch_ty, ok_eff) = infer ctx_ok ok_branch in
       (* Check err branch *)
       let ctx_err = Context.add err_var err_ty ctx in
       let* (err_branch_ty, err_eff) = infer ctx_err err_branch in
       (* Both branches must have same type *)
       let* () = unify loc ok_branch_ty err_branch_ty in
       Ok (apply_subst ok_branch_ty, Effects.union scrut_eff (Effects.union ok_eff err_eff))
     | _ -> Result.Error (NotAResult { loc; actual = scrut_ty }))

  | Record (loc, fields) ->
    let* (row, eff) = infer_record_fields loc ctx fields in
    Ok (TRecord row, eff)

  | Proj (loc, record, field) ->
    let* (record_ty, record_eff) = infer ctx record in
    let record_ty = apply_subst record_ty in
    (match record_ty with
     | TRecord row ->
       (match row_field_type field row with
        | Some ty -> Result.Ok (apply_subst ty, record_eff)
        | None -> Result.Error (MissingField { loc; record_ty; field }))
     | _ -> Result.Error (NotARecord { loc; actual = record_ty }))

  | Nil (_, elem_ty) ->
    Ok (TList elem_ty, Effects.empty)

  | Cons (loc, head, tail) ->
    let* (head_ty, head_eff) = infer ctx head in
    let head_ty_resolved = apply_subst head_ty in
    let* () = match head_ty_resolved with
      | TResult _ ->
        Result.Error (UnhandledResult { loc; result_ty = head_ty_resolved })
      | _ -> Ok ()
    in
    let* tail_eff = check ctx tail (TList head_ty_resolved) in
    Ok (TList head_ty_resolved, Effects.union head_eff tail_eff)

  | Map (loc, func, list) ->
    let* (func_ty, func_eff) = infer ctx func in
    let func_ty = apply_subst func_ty in
    (match func_ty with
     | TArrow (a, arr_eff, b) ->
       (* Effect enforcement: map callback must be pure (use traverse for effects) *)
       let* () =
         if not (Effects.subset arr_eff Effects.empty) then
           Result.Error (EffectViolation { loc; allowed = Effects.empty; actual = arr_eff })
         else Ok ()
       in
       (* Guarantee 1: map function must not return Result, which would
          produce List Result<...> — an unmatched collection of Results *)
       let b_resolved = apply_subst b in
       let* () = match b_resolved with
         | TResult _ ->
           Result.Error (UnhandledResult { loc; result_ty = b_resolved })
         | _ -> Ok ()
       in
       let* list_eff = check ctx list (TList a) in
       Ok (TList b, Effects.union func_eff list_eff)
     | _ -> Result.Error (NotAFunction { loc; actual = func_ty }))

  | Filter (loc, pred, list) ->
    let* (pred_ty, pred_eff) = infer ctx pred in
    let pred_ty = apply_subst pred_ty in
    (match pred_ty with
     | TArrow (a, arr_eff, TBool) ->
       (* Effect enforcement: filter predicate must be pure (use traverse for effects) *)
       let* () =
         if not (Effects.subset arr_eff Effects.empty) then
           Result.Error (EffectViolation { loc; allowed = Effects.empty; actual = arr_eff })
         else Ok ()
       in
       let* list_eff = check ctx list (TList a) in
       Ok (TList a, Effects.union pred_eff list_eff)
     | TArrow (_, _, ret_ty) ->
       Error (TypeMismatch { loc; expected = TBool; actual = ret_ty })
     | _ -> Result.Error (NotAFunction { loc; actual = pred_ty }))

  | Fold (loc, func, init, list) ->
    let* (init_ty, init_eff) = infer ctx init in
    let* (list_ty, list_eff) = infer ctx list in
    let list_ty = apply_subst list_ty in
    (match list_ty with
     | TList elem_ty ->
       (* func should be: acc -> elem -> acc *)
       let expected_func_ty = TArrow (init_ty, Effects.empty,
         TArrow (elem_ty, Effects.empty, init_ty)) in
       let* func_eff = check ctx func expected_func_ty in
       Ok (init_ty, Effects.union (Effects.union init_eff list_eff) func_eff)
     | _ -> Result.Error (NotAList { loc; actual = list_ty }))

  | Traverse (loc, func, list) ->
    let* (func_ty, func_eff) = infer ctx func in
    let func_ty = apply_subst func_ty in
    (match func_ty with
     | TArrow (a, arr_eff, TResult (b, e)) ->
       let* list_eff = check ctx list (TList a) in
       (* traverse returns Result⟨List b, e⟩ *)
       Ok (TResult (TList b, e), Effects.union (Effects.union func_eff list_eff) arr_eff)
     | TArrow (_, _, ret_ty) ->
       Error (NotAResult { loc; actual = ret_ty })
     | _ -> Result.Error (NotAFunction { loc; actual = func_ty }))

  | Use (loc, resource, body) ->
    (* use <resource> in <body>: evaluate resource for effects, then body *)
    let* (res_ty, res_eff) = infer ctx resource in
    (* Guarantee 1: Result values must not be silently discarded via use *)
    let res_ty_resolved = apply_subst res_ty in
    let* () = match res_ty_resolved with
      | TResult _ ->
        Result.Error (UnhandledResult { loc; result_ty = res_ty_resolved })
      | _ -> Ok ()
    in
    let* (body_ty, body_eff) = infer ctx body in
    Ok (body_ty, Effects.union res_eff body_eff)

  | BinOp (loc, left, op, right) ->
    let* (left_ty, left_eff) = infer ctx left in
    let* (right_ty, right_eff) = infer ctx right in
    let eff = Effects.union left_eff right_eff in
    (match op with
     (* Arithmetic: Int -> Int -> Int *)
     | Add | Sub | Mul | Div ->
       let* () = unify loc left_ty TInt in
       let* () = unify loc right_ty TInt in
       Ok (TInt, eff)
     (* Comparison: Int -> Int -> Bool *)
     | Lt | Gt | Le | Ge ->
       let* () = unify loc left_ty TInt in
       let* () = unify loc right_ty TInt in
       Ok (TBool, eff)
     (* Equality: a -> a -> Bool (restricted: no functions or Results) *)
     | Eq | Neq ->
       let* () = unify loc left_ty right_ty in
       let unified = apply_subst left_ty in
       (match unified with
        | TArrow _ ->
          Result.Error (TypeMismatch { loc; expected = TInt; actual = unified })
        | TResult _ ->
          Result.Error (UnhandledResult { loc; result_ty = unified })
        | _ -> Ok (TBool, eff))
     (* Logical: Bool -> Bool -> Bool *)
     | And | Or ->
       let* () = unify loc left_ty TBool in
       let* () = unify loc right_ty TBool in
       Ok (TBool, eff))

  | If (loc, cond, then_branch, else_branch) ->
    let* cond_eff = check ctx cond TBool in
    let* (then_ty, then_eff) = infer ctx then_branch in
    let* (else_ty, else_eff) = infer ctx else_branch in
    let* () = unify loc then_ty else_ty in
    Ok (apply_subst then_ty, Effects.union cond_eff (Effects.union then_eff else_eff))

and check ctx term expected : (Effects.t, type_error) result =
  let expected = apply_subst expected in
  match term, expected with
  (* Check lambda against arrow type: push expected types into body *)
  | Lam (loc, param, param_ty, body), TArrow (exp_param, exp_eff, exp_ret) ->
    let* () = unify loc param_ty exp_param in
    (* Apply substitution: param_ty may have been a TVar now unified to TLinear/TResult *)
    let param_ty = apply_subst param_ty in
    let ctx' = match param_ty with
      | TLinear inner -> Context.add param inner ctx
      | _ -> Context.add param param_ty ctx
    in
    let* body_eff = check ctx' body exp_ret in
    (* Guarantee 1: Result-typed parameters must not be silently discarded *)
    let* () = match param_ty with
      | TResult _ ->
        if not (Syntax.result_is_consumed param body) then
          Result.Error (UnhandledResult { loc; result_ty = param_ty })
        else Ok ()
      | _ -> Ok ()
    in
    (* Effect enforcement: body effects must be subset of declared arrow effects *)
    if not (Effects.subset body_eff exp_eff) then
      Result.Error (EffectViolation { loc; allowed = exp_eff; actual = body_eff })
    else begin
      (* Check linear parameters: must be used exactly once with context splitting *)
      (match param_ty with
       | TLinear _ ->
         (match Syntax.count_linear_uses param body with
          | Error reason ->
            Result.Error (LinearityViolation { loc; var = param; reason })
          | Ok 0 ->
            Result.Error (UnusedLinear { loc; vars = [param] })
          | Ok 1 -> Ok Effects.empty
          | Ok n ->
            Result.Error (LinearityViolation { loc; var = param;
              reason = Printf.sprintf "used %d times (must be exactly once)" n }))
       | _ -> Ok Effects.empty)
    end

  (* Check nil against list type *)
  | Nil (loc, elem_ty), TList exp_elem ->
    let* () = unify loc elem_ty exp_elem in
    Ok Effects.empty

  (* Synthesize and compare (fallback) *)
  | _, _ ->
    let loc = loc_of_term term in
    let* (inferred, eff) = infer ctx term in
    let* () = unify loc expected inferred in
    (* After unification, check arrow effect constraints.
       Unification ignores effects on arrows (by design, since effects are
       directional, not symmetric). But when checking a term against an
       expected arrow type with restricted effects, we must verify the
       inferred arrow's effects are a subset of the expected effects. *)
    let expected' = apply_subst expected in
    let inferred' = apply_subst inferred in
    let rec check_arrow_effects exp inf =
      match exp, inf with
      | TArrow (_, exp_eff, exp_ret), TArrow (_, inf_eff, inf_ret) ->
        if not (Effects.subset inf_eff exp_eff) then
          Result.Error (EffectViolation { loc; allowed = exp_eff; actual = inf_eff })
        else
          check_arrow_effects (apply_subst exp_ret) (apply_subst inf_ret)
      | _ -> Result.Ok ()
    in
    let* () = check_arrow_effects expected' inferred' in
    Ok eff

(* Shared logic for App and Exec: given a resolved function type, check the
   argument and compute the return type with combined effects. *)
and check_application ctx loc func_ty func_eff arg =
  match func_ty with
  | TArrow (param_ty, arr_eff, ret_ty) ->
    (* Unwrap TLinear: linearity is enforced in the function body,
       not at the call site. Caller provides plain T for a !T param. *)
    let check_ty = match param_ty with
      | TLinear inner -> inner
      | _ -> param_ty
    in
    let* arg_eff = check ctx arg check_ty in
    Ok (apply_subst ret_ty, Effects.union (Effects.union func_eff arg_eff) arr_eff)
  | _ -> Result.Error (NotAFunction { loc; actual = func_ty })

and infer_record_fields loc ctx fields =
  (* Check for duplicate fields *)
  let field_names = List.map fst fields in
  let rec check_dups = function
    | [] -> Result.Ok ()
    | f :: rest ->
      if List.mem f rest then Error (DuplicateField { loc; field = f })
      else check_dups rest
  in
  let* () = check_dups field_names in
  (* Infer types for all fields — reject Result-typed values *)
  let rec go acc_eff = function
    | [] -> Result.Ok (REmpty, acc_eff)
    | (name, term) :: rest ->
      let* (ty, eff) = infer ctx term in
      let resolved = apply_subst ty in
      let* () = match resolved with
        | TResult _ ->
          Result.Error (UnhandledResult { loc; result_ty = resolved })
        | _ -> Ok ()
      in
      let* (rest_row, rest_eff) = go (Effects.union acc_eff eff) rest in
      Result.Ok (RExtend (name, resolved, rest_row), rest_eff)
  in
  go Effects.empty fields

(* Type check a program *)
let check_program prog =
  reset_subst ();
  var_counter := 0;
  (* Check for duplicate tool names *)
  let rec check_dup_tools = function
    | [] -> Result.Ok ()
    | (decl : tool_decl) :: rest ->
      if List.exists (fun (d : tool_decl) -> d.tool_name = decl.tool_name) rest then
        Result.Error [DuplicateTool { loc = decl.tool_loc; name = decl.tool_name }]
      else check_dup_tools rest
  in
  let* () = check_dup_tools prog.tools in
  (* Add all tool declarations to context *)
  let ctx = List.fold_left
    (fun c decl -> Context.add_tool decl c)
    Context.empty
    prog.tools
  in
  (* Type check the body *)
  match infer ctx prog.body with
  | Result.Ok (ty, eff) ->
    let final_ty = apply_subst ty in
    (* Guarantee 1: top-level Result must be handled *)
    (match final_ty with
     | TResult _ ->
       let loc = loc_of_term prog.body in
       Result.Error [UnhandledResult { loc; result_ty = final_ty }]
     | _ -> Result.Ok (final_ty, eff))
  | Result.Error e -> Result.Error [e]
