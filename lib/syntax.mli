(** Syntax definitions for λ-Tool

    This module defines the abstract syntax tree for λ-Tool, including:
    - Row types for static field checking
    - Result types for mandatory error handling
    - Linear types for safe resource consumption
    - Effect annotations on function types *)

(** Location information for error reporting *)
type loc = {
  start_line : int;
  start_col : int;
  end_line : int;
  end_col : int;
}
[@@deriving show, eq]

(** Dummy location for generated terms *)
val dummy_loc : loc

(** Binary operators for arithmetic, comparison, and logic *)
type binop =
  | Add | Sub | Mul | Div  (** Arithmetic: +, -, *, / *)
  | Eq | Neq               (** Equality: ==, != *)
  | Lt | Gt | Le | Ge      (** Comparison: <, >, <=, >= *)
  | And | Or               (** Logical: &&, || *)
[@@deriving show, eq]

(** Row types for records - enables static field checking *)
type row =
  | REmpty                           (** Empty row {} *)
  | RExtend of string * ty * row     (** Field extension {f: τ | ρ} *)
  | RVar of string                   (** Row variable ρ *)
[@@deriving show, eq]

(** Types *)
and ty =
  | TUnit                            (** Unit type *)
  | TBool                            (** Boolean type *)
  | TInt                             (** Integer type *)
  | TString                          (** String type *)
  | TRecord of row                   (** Record type with row {f₁: τ₁, ...} *)
  | TList of ty                      (** List type [τ] *)
  | TResult of ty * ty               (** Result type Result⟨Ok, Err⟩ *)
  | TArrow of ty * Effects.t * ty    (** Function type τ₁ -{ε}-> τ₂ *)
  | TLinear of ty                    (** Linear type !τ (must use exactly once) *)
  | TVar of string                   (** Type variable α *)
[@@deriving show, eq]

(** Terms *)
type term =
  | Var of loc * string                              (** Variable reference *)
  | Lam of loc * string * ty * term                  (** Lambda abstraction *)
  | App of loc * term * term                         (** Application *)
  | Let of loc * string * term * term                (** Let binding *)

  (* Literals *)
  | Unit of loc                                      (** Unit value *)
  | Bool of loc * bool                               (** Boolean literal *)
  | Int of loc * int                                 (** Integer literal *)
  | String of loc * string                           (** String literal *)

  (* Tools *)
  | Tool of loc * string                             (** Tool reference *)
  | Exec of loc * term * term                        (** Execute tool with argument *)

  (* Result handling - MANDATORY *)
  | Ok of loc * term                                 (** Success result *)
  | Err of loc * term                                (** Error result *)
  | Match of loc * term * string * term * string * term
      (** Pattern match: match e { Ok(x) => e₁, Err(y) => e₂ } *)

  (* Records with row types *)
  | Record of loc * (string * term) list             (** Record literal *)
  | Proj of loc * term * string                      (** Field projection r.f *)

  (* List operations *)
  | Nil of loc * ty                                  (** Empty list with type *)
  | Cons of loc * term * term                        (** List cons *)

  (* Bounded iteration only - NO general recursion *)
  | Map of loc * term * term                         (** map f xs *)
  | Filter of loc * term * term                      (** filter p xs *)
  | Fold of loc * term * term * term                 (** fold f init xs *)
  | Traverse of loc * term * term                    (** traverse f xs (effectful map) *)

  (* Linear resource operations *)
  | Use of loc * term * term                         (** use token in body *)

  (* Binary operations *)
  | BinOp of loc * term * binop * term               (** e₁ op e₂ *)

  (* Conditionals *)
  | If of loc * term * term * term                   (** if cond then e₁ else e₂ *)
[@@deriving show, eq]

(** Extract location from a term *)
val loc_of_term : term -> loc

(** Tool declarations *)
type tool_decl = {
  tool_name : string;
  tool_loc : loc;
  input_ty : ty;
  output_ty : ty;              (** The Ok type; actual return is Result⟨output_ty, TString⟩ *)
  tool_effect : Effects.t;
}
[@@deriving show, eq]

(** A complete program *)
type program = {
  tools : tool_decl list;
  body : term;
}
[@@deriving show, eq]

(** {2 Human-Readable Pretty Printing} *)

(** Pretty-print a type in human-readable form (e.g. "Int", "{name: String}") *)
val pretty_ty : ty -> string

(** Pretty-print a row type *)
val pretty_row : row -> string

(** Pretty-print an effect (e.g. "Read") *)
val pretty_eff : Effects.eff -> string

(** Pretty-print an effect set (e.g. "{Read, Write}") *)
val pretty_effs : Effects.t -> string

(** {2 Free Variable Analysis} *)

module StringSet : Set.S with type elt = string

(** Free variables in a term *)
val free_vars : term -> StringSet.t

(** Check whether a Result-typed variable is properly consumed in a term.
    A variable is consumed if it only appears as:
    - A match scrutinee (directly matched)
    - A let-rebinding to another name that is itself consumed
    Any other usage (equality, record field, list element, etc.) is an escape. *)
val result_is_consumed : string -> term -> bool

(** Count linear uses of a variable with context splitting for branches.
    For If/Match, both branches must use the variable the same number of times.
    Returns [Error reason] if branches use the variable inconsistently. *)
val count_linear_uses : string -> term -> (int, string) result
