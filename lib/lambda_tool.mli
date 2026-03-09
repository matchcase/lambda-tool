(** λ-Tool: A Prescriptive Type System for Safe LLM Tool Composition

    This library provides a type system with four static guarantees:
    1. No unhandled errors - Result types must be pattern matched
    2. No missing field errors - Row types ensure field existence
    3. No unsafe retry - Linear types prevent double use
    4. Termination - Only bounded iteration constructs *)

(** Re-exported modules *)
module Syntax = Syntax
module Effects = Effects
module Context = Context
module Typing = Typing
module Eval = Eval
module Mock_tools = Mock_tools

(** {1 Parsing} *)

(** Parse a program from a string *)
val parse_string : string -> (Syntax.program, string) result

(** Parse a program from a file *)
val parse_file : string -> (Syntax.program, string) result

(** Parse just a term from a string *)
val parse_term : string -> (Syntax.term, string) result

(** {1 Type Checking} *)

(** Type check a program, returning its type and effects *)
val typecheck : Syntax.program -> (Syntax.ty * Effects.t, Typing.type_error list) result

(** {1 Evaluation} *)

(** Type check and evaluate a program *)
val run : Syntax.program ->
  (Eval.value * Syntax.ty * Effects.t,
   [> `TypeErrors of Typing.type_error list
    | `RuntimeError of Eval.runtime_error]) result

(** Type check and evaluate a program with custom tool executors *)
val run_with_tools :
  (string -> Eval.tool_executor) ->
  Syntax.program ->
  (Eval.value * Syntax.ty * Effects.t,
   [> `TypeErrors of Typing.type_error list
    | `RuntimeError of Eval.runtime_error]) result

(** Type check and evaluate a string *)
val run_string : string ->
  (Eval.value * Syntax.ty * Effects.t,
   [> `ParseError of string
    | `TypeErrors of Typing.type_error list
    | `RuntimeError of Eval.runtime_error]) result

(** Type check and evaluate a string with custom tool executors *)
val run_string_with_tools :
  (string -> Eval.tool_executor) ->
  string ->
  (Eval.value * Syntax.ty * Effects.t,
   [> `ParseError of string
    | `TypeErrors of Typing.type_error list
    | `RuntimeError of Eval.runtime_error]) result

(** {1 Pretty Printing} *)

(** Pretty-print a type *)
val pp_ty : Format.formatter -> Syntax.ty -> unit

(** Pretty-print a value *)
val pp_value : Format.formatter -> Eval.value -> unit
