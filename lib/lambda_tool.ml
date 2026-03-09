(** Main entry point for λ-Tool library *)

module Syntax = Syntax
module Effects = Effects
module Context = Context
module Typing = Typing
module Eval = Eval
module Mock_tools = Mock_tools

(** Parse a program from a string *)
let parse_string s =
  let lexbuf = Lexing.from_string s in
  try
    Ok (Parser.program Lexer.token lexbuf)
  with
  | Lexer.LexError msg -> Error ("Lexer error: " ^ msg)
  | Parser.Error ->
    let pos = Lexing.lexeme_start_p lexbuf in
    Error (Printf.sprintf "Parse error at line %d, column %d"
      pos.Lexing.pos_lnum
      (pos.Lexing.pos_cnum - pos.Lexing.pos_bol + 1))

(** Parse a program from a file *)
let parse_file filename =
  let ic = open_in filename in
  Fun.protect ~finally:(fun () -> close_in ic) (fun () ->
    let content = really_input_string ic (in_channel_length ic) in
    parse_string content)

(** Parse just a term from a string *)
let parse_term s =
  let lexbuf = Lexing.from_string s in
  try
    Ok (Parser.term_only Lexer.token lexbuf)
  with
  | Lexer.LexError msg -> Error ("Lexer error: " ^ msg)
  | Parser.Error ->
    let pos = Lexing.lexeme_start_p lexbuf in
    Error (Printf.sprintf "Parse error at line %d, column %d"
      pos.Lexing.pos_lnum
      (pos.Lexing.pos_cnum - pos.Lexing.pos_bol + 1))

(** Type check a program *)
let typecheck prog =
  Typing.check_program prog

(** Type check and evaluate a program *)
let run prog =
  match Typing.check_program prog with
  | Error errs -> Error (`TypeErrors errs)
  | Ok (ty, eff) ->
    match Eval.eval_program prog with
    | Error e -> Error (`RuntimeError e)
    | Ok v -> Ok (v, ty, eff)

(** Type check and evaluate a program with custom tool executors *)
let run_with_tools get_tool prog =
  match Typing.check_program prog with
  | Error errs -> Error (`TypeErrors errs)
  | Ok (ty, eff) ->
    match Eval.eval_with_tools get_tool [] prog.Syntax.tools prog.Syntax.body with
    | Error e -> Error (`RuntimeError e)
    | Ok v -> Ok (v, ty, eff)

(** Type check and evaluate a string *)
let run_string s =
  match parse_string s with
  | Error e -> Error (`ParseError e)
  | Ok prog -> run prog

(** Type check and evaluate a string with custom tool executors *)
let run_string_with_tools get_tool s =
  match parse_string s with
  | Error e -> Error (`ParseError e)
  | Ok prog -> run_with_tools get_tool prog

(** Pretty-print a type *)
let pp_ty = Syntax.pp_ty

(** Pretty-print a value *)
let pp_value fmt v =
  Format.fprintf fmt "%s" (Eval.string_of_value v)
