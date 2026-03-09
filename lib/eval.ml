(** Reference interpreter for λ-Tool *)

(* Result monad binding operator *)
let (let*) = Result.bind

type value =
  | VUnit
  | VBool of bool
  | VInt of int
  | VString of string
  | VRecord of (string * value) list
  | VList of value list
  | VOk of value
  | VErr of value
  | VClosure of string * Syntax.ty * Syntax.term * env
  | VTool of string
  | VLinear of value * bool ref

and env = (string * value) list
[@@deriving show]

type runtime_error =
  | UnboundVar of string
  | UnboundTool of string
  | TypeErrorAtRuntime of string
  | LinearAlreadyUsed of string
  | OutOfFuel
[@@deriving show]

type tool_executor = value -> (value, string) result

let default_executor name _arg =
  (* Default: tools succeed with a placeholder record *)
  Result.Ok (VRecord [("result", VString ("executed: " ^ name))])

(* Environment operations *)
let lookup_env name env =
  List.assoc_opt name env

let extend_env name value env =
  (name, value) :: env

(* Safe structural equality that handles closures and linear refs *)
let rec value_equal a b =
  match a, b with
  | VUnit, VUnit -> true
  | VBool a, VBool b -> a = b
  | VInt a, VInt b -> a = b
  | VString a, VString b -> a = b
  | VRecord fs1, VRecord fs2 ->
    List.length fs1 = List.length fs2 &&
    let sort fs = List.sort (fun (a, _) (b, _) -> String.compare a b) fs in
    List.for_all2 (fun (n1, v1) (n2, v2) -> n1 = n2 && value_equal v1 v2)
      (sort fs1) (sort fs2)
  | VList vs1, VList vs2 ->
    List.length vs1 = List.length vs2 &&
    List.for_all2 value_equal vs1 vs2
  | VOk a, VOk b -> value_equal a b
  | VErr a, VErr b -> value_equal a b
  | VLinear (a, _), VLinear (b, _) -> value_equal a b
  | VClosure _, _ | _, VClosure _ -> false  (* closures are never equal *)
  | VTool a, VTool b -> a = b
  | _ -> false

(* Fuel-based evaluation *)
let rec eval_fuel fuel get_tool env tools term =
  if fuel <= 0 then Result.Error OutOfFuel
  else
    let fuel = fuel - 1 in
    match term with
    | Syntax.Unit _ -> Result.Ok (VUnit, fuel)
    | Syntax.Bool (_, b) -> Result.Ok (VBool b, fuel)
    | Syntax.Int (_, n) -> Result.Ok (VInt n, fuel)
    | Syntax.String (_, s) -> Result.Ok (VString s, fuel)

    | Syntax.Var (_, name) ->
      (match lookup_env name env with
       | None -> Result.Error (UnboundVar name)
       | Some (VLinear (v, used)) ->
         if !used then Result.Error (LinearAlreadyUsed name)
         else begin
           used := true;
           Result.Ok (v, fuel)
         end
       | Some v -> Result.Ok (v, fuel))

    | Syntax.Lam (_, param, param_ty, body) ->
      Result.Ok (VClosure (param, param_ty, body, env), fuel)

    | Syntax.App (_, func, arg) ->
      let* (func_v, fuel) = eval_fuel fuel get_tool env tools func in
      let* (arg_v, fuel) = eval_fuel fuel get_tool env tools arg in
      (match func_v with
       | VClosure (param, param_ty, body, closure_env) ->
         let arg_v = match param_ty with
           | Syntax.TLinear _ -> VLinear (arg_v, ref false)
           | _ -> arg_v
         in
         let env' = extend_env param arg_v closure_env in
         eval_fuel fuel get_tool env' tools body
       | VTool name ->
         let executor = get_tool name in
         (match executor arg_v with
          | Result.Ok v -> Result.Ok (VOk v, fuel)
          | Result.Error msg -> Result.Ok (VErr (VString msg), fuel))
       | _ -> Result.Error (TypeErrorAtRuntime "expected function"))

    | Syntax.Let (_, name, bound, body) ->
      let* (bound_v, fuel) = eval_fuel fuel get_tool env tools bound in
      let env' = extend_env name bound_v env in
      eval_fuel fuel get_tool env' tools body

    | Syntax.Tool (_, name) ->
      if List.exists (fun (d : Syntax.tool_decl) -> d.tool_name = name) tools then
        Result.Ok (VTool name, fuel)
      else
        Result.Error (UnboundTool name)

    | Syntax.Exec (_, tool_term, arg) ->
      let* (tool_v, fuel) = eval_fuel fuel get_tool env tools tool_term in
      let* (arg_v, fuel) = eval_fuel fuel get_tool env tools arg in
      (match tool_v with
       | VTool name ->
         let executor = get_tool name in
         (match executor arg_v with
          | Result.Ok v -> Result.Ok (VOk v, fuel)
          | Result.Error msg -> Result.Ok (VErr (VString msg), fuel))
       | VClosure (param, param_ty, body, closure_env) ->
         let arg_v = match param_ty with
           | Syntax.TLinear _ -> VLinear (arg_v, ref false)
           | _ -> arg_v
         in
         let env' = extend_env param arg_v closure_env in
         eval_fuel fuel get_tool env' tools body
       | _ -> Result.Error (TypeErrorAtRuntime "expected tool or function"))

    | Syntax.Ok (_, inner) ->
      let* (v, fuel) = eval_fuel fuel get_tool env tools inner in
      Result.Ok (VOk v, fuel)

    | Syntax.Err (_, inner) ->
      let* (v, fuel) = eval_fuel fuel get_tool env tools inner in
      Result.Ok (VErr v, fuel)

    | Syntax.Match (_, scrutinee, ok_var, ok_branch, err_var, err_branch) ->
      let* (scrut_v, fuel) = eval_fuel fuel get_tool env tools scrutinee in
      (match scrut_v with
       | VOk v ->
         let env' = extend_env ok_var v env in
         eval_fuel fuel get_tool env' tools ok_branch
       | VErr v ->
         let env' = extend_env err_var v env in
         eval_fuel fuel get_tool env' tools err_branch
       | _ -> Result.Error (TypeErrorAtRuntime "expected Result"))

    | Syntax.Record (_, fields) ->
      let rec eval_fields fuel acc = function
        | [] -> Result.Ok (VRecord (List.rev acc), fuel)
        | (name, term) :: rest ->
          let* (v, fuel) = eval_fuel fuel get_tool env tools term in
          eval_fields fuel ((name, v) :: acc) rest
      in
      eval_fields fuel [] fields

    | Syntax.Proj (_, record, field) ->
      let* (record_v, fuel) = eval_fuel fuel get_tool env tools record in
      (match record_v with
       | VRecord fields ->
         (match List.assoc_opt field fields with
          | Some v -> Result.Ok (v, fuel)
          | None -> Result.Error (TypeErrorAtRuntime ("missing field: " ^ field)))
       | _ -> Result.Error (TypeErrorAtRuntime "expected record"))

    | Syntax.Nil _ -> Result.Ok (VList [], fuel)

    | Syntax.Cons (_, head, tail) ->
      let* (head_v, fuel) = eval_fuel fuel get_tool env tools head in
      let* (tail_v, fuel) = eval_fuel fuel get_tool env tools tail in
      (match tail_v with
       | VList vs -> Result.Ok (VList (head_v :: vs), fuel)
       | _ -> Result.Error (TypeErrorAtRuntime "expected list"))

    | Syntax.Map (_, func, list) ->
      let* (func_v, fuel) = eval_fuel fuel get_tool env tools func in
      let* (list_v, fuel) = eval_fuel fuel get_tool env tools list in
      (match list_v with
       | VList vs ->
         let rec map_values fuel acc = function
           | [] -> Result.Ok (VList (List.rev acc), fuel)
           | v :: rest ->
             let* (result, fuel) = apply_fuel fuel get_tool tools func_v v in
             map_values fuel (result :: acc) rest
         in
         map_values fuel [] vs
       | _ -> Result.Error (TypeErrorAtRuntime "expected list"))

    | Syntax.Filter (_, pred, list) ->
      let* (pred_v, fuel) = eval_fuel fuel get_tool env tools pred in
      let* (list_v, fuel) = eval_fuel fuel get_tool env tools list in
      (match list_v with
       | VList vs ->
         let rec filter_values fuel acc = function
           | [] -> Result.Ok (VList (List.rev acc), fuel)
           | v :: rest ->
             let* (result, fuel) = apply_fuel fuel get_tool tools pred_v v in
             (match result with
              | VBool true -> filter_values fuel (v :: acc) rest
              | VBool false -> filter_values fuel acc rest
              | _ -> Result.Error (TypeErrorAtRuntime "predicate must return bool"))
         in
         filter_values fuel [] vs
       | _ -> Result.Error (TypeErrorAtRuntime "expected list"))

    | Syntax.Fold (_, func, init, list) ->
      let* (func_v, fuel) = eval_fuel fuel get_tool env tools func in
      let* (init_v, fuel) = eval_fuel fuel get_tool env tools init in
      let* (list_v, fuel) = eval_fuel fuel get_tool env tools list in
      (match list_v with
       | VList vs ->
         let rec fold_values fuel acc = function
           | [] -> Result.Ok (acc, fuel)
           | v :: rest ->
             let* (f_acc, fuel) = apply_fuel fuel get_tool tools func_v acc in
             let* (new_acc, fuel) = apply_fuel fuel get_tool tools f_acc v in
             fold_values fuel new_acc rest
         in
         fold_values fuel init_v vs
       | _ -> Result.Error (TypeErrorAtRuntime "expected list"))

    | Syntax.Traverse (_, func, list) ->
      let* (func_v, fuel) = eval_fuel fuel get_tool env tools func in
      let* (list_v, fuel) = eval_fuel fuel get_tool env tools list in
      (match list_v with
       | VList vs ->
         let rec traverse_values fuel acc = function
           | [] -> Result.Ok (VOk (VList (List.rev acc)), fuel)
           | v :: rest ->
             let* (result, fuel) = apply_fuel fuel get_tool tools func_v v in
             (match result with
              | VOk v' -> traverse_values fuel (v' :: acc) rest
              | VErr e -> Result.Ok (VErr e, fuel)
              | _ -> Result.Error (TypeErrorAtRuntime "traverse function must return Result"))
         in
         traverse_values fuel [] vs
       | _ -> Result.Error (TypeErrorAtRuntime "expected list"))

    | Syntax.Use (_, resource, body) ->
      (* Evaluate resource for effects, discard value, then evaluate body *)
      let* (_res_v, fuel) = eval_fuel fuel get_tool env tools resource in
      eval_fuel fuel get_tool env tools body

    | Syntax.BinOp (_, left, op, right) ->
      (* Short-circuit And/Or: only evaluate right operand when needed *)
      (match op with
       | Syntax.And ->
         let* (left_v, fuel) = eval_fuel fuel get_tool env tools left in
         (match left_v with
          | VBool false -> Result.Ok (VBool false, fuel)
          | VBool true ->
            let* (right_v, fuel) = eval_fuel fuel get_tool env tools right in
            (match right_v with
             | VBool b -> Result.Ok (VBool b, fuel)
             | _ -> Result.Error (TypeErrorAtRuntime "type error in binary operation"))
          | _ -> Result.Error (TypeErrorAtRuntime "type error in binary operation"))
       | Syntax.Or ->
         let* (left_v, fuel) = eval_fuel fuel get_tool env tools left in
         (match left_v with
          | VBool true -> Result.Ok (VBool true, fuel)
          | VBool false ->
            let* (right_v, fuel) = eval_fuel fuel get_tool env tools right in
            (match right_v with
             | VBool b -> Result.Ok (VBool b, fuel)
             | _ -> Result.Error (TypeErrorAtRuntime "type error in binary operation"))
          | _ -> Result.Error (TypeErrorAtRuntime "type error in binary operation"))
       | _ ->
         let* (left_v, fuel) = eval_fuel fuel get_tool env tools left in
         let* (right_v, fuel) = eval_fuel fuel get_tool env tools right in
         (match op, left_v, right_v with
          (* Arithmetic *)
          | Syntax.Add, VInt a, VInt b -> Result.Ok (VInt (a + b), fuel)
          | Syntax.Sub, VInt a, VInt b -> Result.Ok (VInt (a - b), fuel)
          | Syntax.Mul, VInt a, VInt b -> Result.Ok (VInt (a * b), fuel)
          | Syntax.Div, VInt a, VInt b ->
            Result.Ok (VInt (if b = 0 then 0 else a / b), fuel)
          (* Comparison *)
          | Syntax.Lt, VInt a, VInt b -> Result.Ok (VBool (a < b), fuel)
          | Syntax.Gt, VInt a, VInt b -> Result.Ok (VBool (a > b), fuel)
          | Syntax.Le, VInt a, VInt b -> Result.Ok (VBool (a <= b), fuel)
          | Syntax.Ge, VInt a, VInt b -> Result.Ok (VBool (a >= b), fuel)
          (* Equality - structural, safe for all value types *)
          | Syntax.Eq, a, b -> Result.Ok (VBool (value_equal a b), fuel)
          | Syntax.Neq, a, b -> Result.Ok (VBool (not (value_equal a b)), fuel)
          | _ -> Result.Error (TypeErrorAtRuntime "type error in binary operation")))

    | Syntax.If (_, cond, then_branch, else_branch) ->
      let* (cond_v, fuel) = eval_fuel fuel get_tool env tools cond in
      (match cond_v with
       | VBool true -> eval_fuel fuel get_tool env tools then_branch
       | VBool false -> eval_fuel fuel get_tool env tools else_branch
       | _ -> Result.Error (TypeErrorAtRuntime "condition must be boolean"))

and apply_fuel fuel get_tool tools func_v arg_v =
  match func_v with
  | VClosure (param, param_ty, body, closure_env) ->
    let arg_v = match param_ty with
      | Syntax.TLinear _ -> VLinear (arg_v, ref false)
      | _ -> arg_v
    in
    let env' = extend_env param arg_v closure_env in
    eval_fuel fuel get_tool env' tools body
  | VTool name ->
    let executor = get_tool name in
    (match executor arg_v with
     | Result.Ok v -> Result.Ok (VOk v, fuel)
     | Result.Error msg -> Result.Ok (VErr (VString msg), fuel))
  | _ -> Result.Error (TypeErrorAtRuntime "expected function")

(* Public API *)

let eval_with_tools get_tool env tools term =
  match eval_fuel max_int get_tool env tools term with
  | Result.Ok (v, _) -> Result.Ok v
  | Result.Error e -> Result.Error e

let eval env tools term =
  eval_with_tools default_executor env tools term

let eval_with_fuel fuel env tools term =
  match eval_fuel fuel default_executor env tools term with
  | Result.Ok (v, _) -> Result.Ok v
  | Result.Error e -> Result.Error e

let eval_counted fuel env tools term =
  eval_fuel fuel default_executor env tools term

let eval_program prog =
  eval [] prog.Syntax.tools prog.Syntax.body

(* Value utilities *)

let rec string_of_value = function
  | VUnit -> "()"
  | VBool b -> string_of_bool b
  | VInt n -> string_of_int n
  | VString s -> "\"" ^ String.escaped s ^ "\""
  | VRecord fields ->
    let field_strs = List.map
      (fun (name, v) -> name ^ " = " ^ string_of_value v)
      fields
    in
    "{" ^ String.concat ", " field_strs ^ "}"
  | VList vs ->
    "[" ^ String.concat ", " (List.map string_of_value vs) ^ "]"
  | VOk v -> "Ok(" ^ string_of_value v ^ ")"
  | VErr v -> "Err(" ^ string_of_value v ^ ")"
  | VClosure _ -> "<closure>"
  | VTool name -> "<tool:" ^ name ^ ">"
  | VLinear (v, _) -> "!" ^ string_of_value v

let pretty_runtime_error = function
  | UnboundVar name -> "Unbound variable '" ^ name ^ "'"
  | UnboundTool name -> "Unknown tool '" ^ name ^ "'"
  | TypeErrorAtRuntime msg -> "Runtime type error: " ^ msg
  | LinearAlreadyUsed name -> "Linear variable '" ^ name ^ "' already used"
  | OutOfFuel -> "Evaluation exceeded fuel limit"

let is_error = function
  | VErr _ -> true
  | _ -> false

let is_ok = function
  | VOk _ -> true
  | _ -> false

let unwrap = function
  | VOk v | VErr v -> Some v
  | _ -> None
