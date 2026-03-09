(** Syntax definitions for λ-Tool *)

type loc = {
  start_line : int;
  start_col : int;
  end_line : int;
  end_col : int;
}
[@@deriving show, eq]

let dummy_loc = {
  start_line = 0;
  start_col = 0;
  end_line = 0;
  end_col = 0;
}

type row =
  | REmpty
  | RExtend of string * ty * row
  | RVar of string
[@@deriving show, eq]

and ty =
  | TUnit
  | TBool
  | TInt
  | TString
  | TRecord of row
  | TList of ty
  | TResult of ty * ty
  | TArrow of ty * Effects.t * ty
  | TLinear of ty
  | TVar of string
[@@deriving show, eq]

type binop =
  | Add | Sub | Mul | Div  (* Arithmetic *)
  | Eq | Neq               (* Equality *)
  | Lt | Gt | Le | Ge      (* Comparison *)
  | And | Or               (* Logical *)
[@@deriving show, eq]

type term =
  | Var of loc * string
  | Lam of loc * string * ty * term
  | App of loc * term * term
  | Let of loc * string * term * term

  (* Literals *)
  | Unit of loc
  | Bool of loc * bool
  | Int of loc * int
  | String of loc * string

  (* Tools *)
  | Tool of loc * string
  | Exec of loc * term * term

  (* Result handling *)
  | Ok of loc * term
  | Err of loc * term
  | Match of loc * term * string * term * string * term

  (* Records *)
  | Record of loc * (string * term) list
  | Proj of loc * term * string

  (* Lists *)
  | Nil of loc * ty
  | Cons of loc * term * term

  (* Bounded iteration *)
  | Map of loc * term * term
  | Filter of loc * term * term
  | Fold of loc * term * term * term
  | Traverse of loc * term * term

  (* Linear resources *)
  | Use of loc * term * term

  (* Binary operations *)
  | BinOp of loc * term * binop * term

  (* Conditionals *)
  | If of loc * term * term * term
[@@deriving show, eq]

let loc_of_term = function
  | Var (loc, _) -> loc
  | Lam (loc, _, _, _) -> loc
  | App (loc, _, _) -> loc
  | Let (loc, _, _, _) -> loc
  | Unit loc -> loc
  | Bool (loc, _) -> loc
  | Int (loc, _) -> loc
  | String (loc, _) -> loc
  | Tool (loc, _) -> loc
  | Exec (loc, _, _) -> loc
  | Ok (loc, _) -> loc
  | Err (loc, _) -> loc
  | Match (loc, _, _, _, _, _) -> loc
  | Record (loc, _) -> loc
  | Proj (loc, _, _) -> loc
  | Nil (loc, _) -> loc
  | Cons (loc, _, _) -> loc
  | Map (loc, _, _) -> loc
  | Filter (loc, _, _) -> loc
  | Fold (loc, _, _, _) -> loc
  | Traverse (loc, _, _) -> loc
  | Use (loc, _, _) -> loc
  | BinOp (loc, _, _, _) -> loc
  | If (loc, _, _, _) -> loc

type tool_decl = {
  tool_name : string;
  tool_loc : loc;
  input_ty : ty;
  output_ty : ty;
  tool_effect : Effects.t;
}
[@@deriving show, eq]

type program = {
  tools : tool_decl list;
  body : term;
}
[@@deriving show, eq]

(* Human-readable type pretty-printing *)

let pretty_eff = function
  | Effects.Read -> "Read"
  | Effects.Write -> "Write"
  | Effects.Network -> "Network"

let pretty_effs eff =
  "{" ^ String.concat ", " (List.map pretty_eff (Effects.to_list eff)) ^ "}"

let rec pretty_ty = function
  | TUnit -> "Unit"
  | TBool -> "Bool"
  | TInt -> "Int"
  | TString -> "String"
  | TRecord row -> "{" ^ pretty_row row ^ "}"
  | TList t -> "List " ^ pretty_ty_atom t
  | TResult (ok, err) -> "Result<" ^ pretty_ty ok ^ ", " ^ pretty_ty err ^ ">"
  | TArrow (a, eff, b) ->
    pretty_ty_atom a ^ " -{" ^
    String.concat ", " (List.map pretty_eff (Effects.to_list eff)) ^
    "}-> " ^ pretty_ty b
  | TLinear t -> "!" ^ pretty_ty_atom t
  | TVar v -> "'" ^ v

and pretty_ty_atom ty =
  match ty with
  | TUnit | TBool | TInt | TString | TVar _ -> pretty_ty ty
  | _ -> "(" ^ pretty_ty ty ^ ")"

and pretty_row = function
  | REmpty -> ""
  | RExtend (name, ty, REmpty) -> name ^ ": " ^ pretty_ty ty
  | RExtend (name, ty, rest) ->
    name ^ ": " ^ pretty_ty ty ^ ", " ^ pretty_row rest
  | RVar v -> ".." ^ v

(* Free variable analysis for terms *)

module StringSet = Set.Make(String)

let rec free_vars term =
  match term with
  | Unit _ | Bool _ | Int _ | String _ | Nil _ | Tool _ -> StringSet.empty
  | Var (_, name) -> StringSet.singleton name
  | Lam (_, param, _, body) -> StringSet.remove param (free_vars body)
  | App (_, func, arg) -> StringSet.union (free_vars func) (free_vars arg)
  | Let (_, name, bound, body) ->
    StringSet.union (free_vars bound) (StringSet.remove name (free_vars body))
  | Exec (_, tool_term, arg) -> StringSet.union (free_vars tool_term) (free_vars arg)
  | Ok (_, inner) | Err (_, inner) -> free_vars inner
  | Match (_, scrut, ok_var, ok_branch, err_var, err_branch) ->
    StringSet.union (free_vars scrut)
      (StringSet.union
        (StringSet.remove ok_var (free_vars ok_branch))
        (StringSet.remove err_var (free_vars err_branch)))
  | Record (_, fields) ->
    List.fold_left (fun acc (_, t) -> StringSet.union acc (free_vars t))
      StringSet.empty fields
  | Proj (_, record, _) -> free_vars record
  | Cons (_, head, tail) -> StringSet.union (free_vars head) (free_vars tail)
  | Map (_, func, list) | Filter (_, func, list) | Traverse (_, func, list) ->
    StringSet.union (free_vars func) (free_vars list)
  | Fold (_, func, init, list) ->
    StringSet.union (free_vars func)
      (StringSet.union (free_vars init) (free_vars list))
  | Use (_, resource, body) -> StringSet.union (free_vars resource) (free_vars body)
  | BinOp (_, left, _, right) -> StringSet.union (free_vars left) (free_vars right)
  | If (_, cond, then_branch, else_branch) ->
    StringSet.union (free_vars cond)
      (StringSet.union (free_vars then_branch) (free_vars else_branch))

(* Result consumption analysis.
   Checks whether a variable of Result type is properly consumed in a term:
   the variable must appear at least once, and every occurrence must be in a
   "consumed" position — directly as a match scrutinee, or let-rebound to a
   name that is itself consumed. Any other usage (equality, record field,
   list element, function argument, bare reference, etc.) is an escape. *)
let rec result_is_consumed var term =
  (* First check: var must be free in the term *)
  if not (StringSet.mem var (free_vars term)) then false
  else all_uses_consumed var term

(* Check that every occurrence of var in term is in a consumed position.
   Precondition: var IS free in term. *)
and all_uses_consumed var term =
  match term with
  | Unit _ | Bool _ | Int _ | String _ | Nil _ | Tool _ -> true
  | Var (_, name) ->
    (* A bare reference to the Result variable is an escape *)
    name <> var
  | Lam (_, param, _, body) ->
    if param = var then true (* shadowed *) else all_uses_consumed var body
  | App (_, func, arg) ->
    (not (StringSet.mem var (free_vars func)) || all_uses_consumed var func)
    && (not (StringSet.mem var (free_vars arg)) || all_uses_consumed var arg)
  | Let (_, name, bound, body) ->
    if name = var then
      (* Shadowed in body — just check bound doesn't escape *)
      all_uses_consumed var bound
    else if StringSet.mem var (free_vars bound) then
      (* var appears in bound: only valid as direct rebinding or match scrutinee *)
      (match bound with
       | Var (_, v) when v = var ->
         (* let y = x in body: x is consumed iff y is consumed in body *)
         result_is_consumed name body
         && (not (StringSet.mem var (free_vars body)) || all_uses_consumed var body)
       | Match (_, scrut, _, ok_branch, _, err_branch) ->
         (* var used as match scrutinee in bound expr — consumed *)
         scrutinee_consumes var scrut
         && (not (StringSet.mem var (free_vars ok_branch)) || all_uses_consumed var ok_branch)
         && (not (StringSet.mem var (free_vars err_branch)) || all_uses_consumed var err_branch)
         && (not (StringSet.mem var (free_vars body)) || all_uses_consumed var body)
       | _ -> false  (* var used in non-consumed position in bound expr *)
      )
    else
      all_uses_consumed var body
  | Exec (_, tool_term, arg) ->
    (not (StringSet.mem var (free_vars tool_term)) || all_uses_consumed var tool_term)
    && (not (StringSet.mem var (free_vars arg)) || all_uses_consumed var arg)
  | Ok (_, inner) | Err (_, inner) -> all_uses_consumed var inner
  | Match (_, scrut, ok_var, ok_branch, err_var, err_branch) ->
    (* The scrutinee position IS a consumed position for Results *)
    scrutinee_consumes var scrut
    && (let ok_shadowed = ok_var = var in
        let err_shadowed = err_var = var in
        let in_ok = not ok_shadowed && StringSet.mem var (free_vars ok_branch) in
        let in_err = not err_shadowed && StringSet.mem var (free_vars err_branch) in
        (* Branches: var must appear consumed in BOTH or NEITHER.
           If it appears in only one branch, the other drops it at runtime. *)
        (in_ok = in_err)
        && (not in_ok || all_uses_consumed var ok_branch)
        && (not in_err || all_uses_consumed var err_branch))
  | Record (_, fields) ->
    List.for_all (fun (_, t) ->
      not (StringSet.mem var (free_vars t)) || all_uses_consumed var t) fields
  | Proj (_, record, _) -> all_uses_consumed var record
  | Cons (_, head, tail) ->
    (not (StringSet.mem var (free_vars head)) || all_uses_consumed var head)
    && (not (StringSet.mem var (free_vars tail)) || all_uses_consumed var tail)
  | Map (_, func, list) | Filter (_, func, list) | Traverse (_, func, list) ->
    (not (StringSet.mem var (free_vars func)) || all_uses_consumed var func)
    && (not (StringSet.mem var (free_vars list)) || all_uses_consumed var list)
  | Fold (_, func, init, list) ->
    (not (StringSet.mem var (free_vars func)) || all_uses_consumed var func)
    && (not (StringSet.mem var (free_vars init)) || all_uses_consumed var init)
    && (not (StringSet.mem var (free_vars list)) || all_uses_consumed var list)
  | Use (_, resource, body) ->
    (not (StringSet.mem var (free_vars resource)) || all_uses_consumed var resource)
    && (not (StringSet.mem var (free_vars body)) || all_uses_consumed var body)
  | BinOp (_, left, _, right) ->
    (not (StringSet.mem var (free_vars left)) || all_uses_consumed var left)
    && (not (StringSet.mem var (free_vars right)) || all_uses_consumed var right)
  | If (_, cond, then_branch, else_branch) ->
    let in_cond = StringSet.mem var (free_vars cond) in
    let in_then = StringSet.mem var (free_vars then_branch) in
    let in_else = StringSet.mem var (free_vars else_branch) in
    (* Condition: if var appears, it must be consumed there *)
    (not in_cond || all_uses_consumed var cond)
    (* Branches: var must appear consumed in BOTH or NEITHER.
       If it appears in only one branch, the other branch silently drops it
       at runtime, violating mandatory Result handling. *)
    && (in_then = in_else)
    && (not in_then || all_uses_consumed var then_branch)
    && (not in_else || all_uses_consumed var else_branch)

(* Check that var is directly used as a match scrutinee *)
and scrutinee_consumes var scrut =
  match scrut with
  | Var (_, name) -> name = var
  | _ -> not (StringSet.mem var (free_vars scrut))

(* Linear use counting with context splitting for branches.
   For If/Match, both branches must use the variable the same number of times
   (since only one branch executes at runtime). Returns Error on branch mismatch. *)
let count_linear_uses var term =
  let (let*) = Result.bind in
  let rec go = function
    | Unit _ | Bool _ | Int _ | String _ | Nil _ | Tool _ -> Result.Ok 0
    | Var (_, name) -> Ok (if name = var then 1 else 0)
    | Lam (_, param, _, body) ->
      if param = var then Ok 0  (* shadowed — no uses of our var *)
      else if StringSet.mem var (free_vars body) then
        (* Linear variable captured by inner lambda. Closures can be called
           multiple times (e.g., passed to map/filter/fold), so capturing
           a linear variable would allow unbounded runtime uses. Reject. *)
        Error (Printf.sprintf
          "linear variable '%s' captured by closure (closures may be called multiple times)"
          var)
      else Ok 0  (* not free in body — no uses *)
    | App (_, func, arg) ->
      let* f = go func in
      let* a = go arg in
      Ok (f + a)
    | Let (_, name, bound, body) ->
      let* b = go bound in
      let* rest = if name = var then Ok 0 else go body in
      Ok (b + rest)
    | Exec (_, tool_term, arg) ->
      let* t = go tool_term in
      let* a = go arg in
      Ok (t + a)
    | Ok (_, inner) | Err (_, inner) -> go inner
    | Match (_, scrut, ok_var, ok_branch, err_var, err_branch) ->
      let* s = go scrut in
      let* ok_uses = if ok_var = var then Ok 0 else go ok_branch in
      let* err_uses = if err_var = var then Ok 0 else go err_branch in
      (* Context splitting: both branches must use the variable equally *)
      if ok_uses = err_uses then Ok (s + ok_uses)
      else Error (Printf.sprintf
        "linear variable '%s' used %d time(s) in Ok branch but %d time(s) in Err branch"
        var ok_uses err_uses)
    | Record (_, fields) ->
      List.fold_left (fun acc (_, t) ->
        let* a = acc in
        let* n = go t in
        Ok (a + n)) (Ok 0) fields
    | Proj (_, record, _) -> go record
    | Cons (_, head, tail) ->
      let* h = go head in
      let* t = go tail in
      Ok (h + t)
    | Map (_, func, list) | Filter (_, func, list) | Traverse (_, func, list) ->
      let* f = go func in
      let* l = go list in
      Ok (f + l)
    | Fold (_, func, init, list) ->
      let* f = go func in
      let* i = go init in
      let* l = go list in
      Ok (f + i + l)
    | Use (_, resource, body) ->
      let* r = go resource in
      let* b = go body in
      Ok (r + b)
    | BinOp (_, left, _, right) ->
      let* l = go left in
      let* r = go right in
      Ok (l + r)
    | If (_, cond, then_branch, else_branch) ->
      let* c = go cond in
      let* t = go then_branch in
      let* e = go else_branch in
      (* Context splitting: both branches must use the variable equally *)
      if t = e then Ok (c + t)
      else Error (Printf.sprintf
        "linear variable '%s' used %d time(s) in then-branch but %d time(s) in else-branch"
        var t e)
  in
  go term
