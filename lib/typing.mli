(** Bidirectional type checker for λ-Tool

    Checking mode pushes expected types into lambdas and nil literals,
    and enforces effect subset constraints on arrow types.

    This implements the four guarantees:
    1. No unhandled errors - Result types must be pattern matched
    2. No missing field errors - Row types ensure field existence
    3. No unsafe retry - Linear types prevent double use
    4. Termination - Only bounded iteration constructs

    {b Important}: The type checker uses module-level mutable state for
    unification substitutions. Only {!check_program} properly resets this
    state. Do not call internal functions directly. *)

open Syntax

(** Type errors *)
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

(** Pretty print a type error *)
val pp_error : Format.formatter -> type_error -> unit

(** Format error with source location *)
val format_error : type_error -> string

(** Type check a complete program.

    This is the only safe entry point. It resets all mutable unification
    state before type checking, ensuring no stale substitutions leak
    between invocations. *)
val check_program : program -> (ty * Effects.t, type_error list) result
