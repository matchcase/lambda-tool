(* Lexer for λ-Tool *)

{
open Parser

exception LexError of string

let keyword_table = Hashtbl.create 32
let () = List.iter (fun (kw, tok) -> Hashtbl.add keyword_table kw tok)
  [ "let", LET
  ; "in", IN
  ; "fn", FN
  ; "tool", TOOL
  ; "exec", EXEC
  ; "match", MATCH
  ; "Ok", OK
  ; "Err", ERR
  ; "map", MAP
  ; "filter", FILTER
  ; "fold", FOLD
  ; "traverse", TRAVERSE
  ; "use", USE
  ; "if", IF
  ; "then", THEN
  ; "else", ELSE
  ; "true", TRUE
  ; "false", FALSE
  ; "Unit", TUNIT
  ; "Bool", TBOOL
  ; "Int", TINT
  ; "String", TSTRING
  ; "List", TLIST
  ; "Result", TRESULT
  ; "Linear", TLINEAR
  ; "Pure", PURE
  ; "Read", READ
  ; "Write", WRITE
  ; "Network", NETWORK
  ]

let process_escapes s =
  let buf = Buffer.create (String.length s) in
  let len = String.length s in
  let rec go i =
    if i >= len then Buffer.contents buf
    else if s.[i] = '\\' && i + 1 < len then begin
      (match s.[i+1] with
       | 'n' -> Buffer.add_char buf '\n'
       | 't' -> Buffer.add_char buf '\t'
       | '\\' -> Buffer.add_char buf '\\'
       | '"' -> Buffer.add_char buf '"'
       | c -> Buffer.add_char buf '\\'; Buffer.add_char buf c);
      go (i + 2)
    end else begin
      Buffer.add_char buf s.[i];
      go (i + 1)
    end
  in
  go 0

}

let digit = ['0'-'9']
let alpha = ['a'-'z' 'A'-'Z']
let ident = (alpha | '_') (alpha | digit | '_' | '\'')*
let whitespace = [' ' '\t']+
let newline = '\r' | '\n' | "\r\n"

rule token = parse
  | whitespace    { token lexbuf }
  | newline       { Lexing.new_line lexbuf; token lexbuf }
  | "//" [^ '\n']* { token lexbuf }  (* Line comments *)
  | "(*"          { comment lexbuf; token lexbuf }  (* Block comments *)

  (* Punctuation *)
  | '('           { LPAREN }
  | ')'           { RPAREN }
  | '{'           { LBRACE }
  | '}'           { RBRACE }
  | '['           { LBRACKET }
  | ']'           { RBRACKET }
  | ','           { COMMA }
  | '.'           { DOT }
  | ':'           { COLON }
  | ';'           { SEMI }
  | '='           { EQ }
  | "->"          { ARROW }
  | "-{"          { EFFARROW_L }
  | "}->"         { EFFARROW_R }
  | "=>"          { FATARROW }
  | '|'           { PIPE }
  | '!'           { BANG }
  | '<'           { LANGLE }
  | '>'           { RANGLE }

  (* Arithmetic and comparison operators *)
  | '+'           { PLUS }
  | '-'           { MINUS }
  | '*'           { STAR }
  | '/'           { SLASH }
  | "=="          { EQEQ }
  | "!="          { NEQ }
  | "<="          { LE }
  | ">="          { GE }
  | "&&"          { AND }
  | "||"          { OR }

  (* Literals *)
  | digit+ as n   { match int_of_string_opt n with
                     | Some i -> INT i
                     | None -> raise (LexError ("Integer literal overflow: " ^ n)) }
  | '"' ([^ '"' '\\'] | '\\' _)* '"' as s
    { STRING (process_escapes (String.sub s 1 (String.length s - 2))) }

  (* Identifiers and keywords *)
  | ident as id   {
      match Hashtbl.find_opt keyword_table id with
      | Some tok -> tok
      | None -> IDENT id
    }

  | eof           { EOF }
  | _ as c        { raise (LexError (Printf.sprintf "Unexpected character: %c" c)) }

and comment = parse
  | "*)"          { () }
  | "(*"          { comment lexbuf; comment lexbuf }
  | newline       { Lexing.new_line lexbuf; comment lexbuf }
  | _             { comment lexbuf }
  | eof           { raise (LexError "Unterminated comment") }
