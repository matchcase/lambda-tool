(** Reference interpreter for λ-Tool

    This interpreter is designed to demonstrate that well-typed programs
    don't get stuck. It uses fuel-based evaluation for termination testing. *)

open Syntax

(** Runtime values *)
type value =
  | VUnit
  | VBool of bool
  | VInt of int
  | VString of string
  | VRecord of (string * value) list
  | VList of value list
  | VOk of value
  | VErr of value
  | VClosure of string * ty * term * env
  | VTool of string
  | VLinear of value * bool ref  (** Linear value with used flag *)

(** Runtime environment *)
and env = (string * value) list
[@@deriving show]

(** Runtime errors (should not occur for well-typed programs) *)
type runtime_error =
  | UnboundVar of string
  | UnboundTool of string
  | TypeErrorAtRuntime of string
  | LinearAlreadyUsed of string
  | OutOfFuel
[@@deriving show]

(** Human-readable runtime error message *)
val pretty_runtime_error : runtime_error -> string

(** Evaluate a term with unlimited fuel *)
val eval : env -> tool_decl list -> term -> (value, runtime_error) result

(** Evaluate a term with limited fuel (for termination testing) *)
val eval_with_fuel : int -> env -> tool_decl list -> term -> (value, runtime_error) result

(** Evaluate a complete program *)
val eval_program : program -> (value, runtime_error) result

(** Evaluate with fuel and return remaining fuel *)
val eval_counted : int -> env -> tool_decl list -> term -> (value * int, runtime_error) result

(** {2 Tool Simulation} *)

(** Tool executor function type *)
type tool_executor = value -> (value, string) result

(** Default tool executor (always succeeds with a placeholder) *)
val default_executor : string -> tool_executor

(** Evaluate with custom tool executors *)
val eval_with_tools :
  (string -> tool_executor) ->
  env ->
  tool_decl list ->
  term ->
  (value, runtime_error) result

(** {2 Value Utilities} *)

(** Convert value to string for display *)
val string_of_value : value -> string

(** Check if a value is an error *)
val is_error : value -> bool

(** Check if a value is OK *)
val is_ok : value -> bool

(** Extract the inner value from Result *)
val unwrap : value -> value option
