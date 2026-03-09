(* Parser for λ-Tool *)

%{
open Syntax

let make_loc startpos endpos = {
  start_line = startpos.Lexing.pos_lnum;
  start_col = startpos.Lexing.pos_cnum - startpos.Lexing.pos_bol + 1;
  end_line = endpos.Lexing.pos_lnum;
  end_col = endpos.Lexing.pos_cnum - endpos.Lexing.pos_bol + 1;
}

(* Fresh type variable counter for list literal desugaring.
   Each [a, b, c] literal gets its own unique type variable for the
   nil-terminator so that two list literals don't share a type variable
   and accidentally unify their element types. *)
let list_var_counter = ref 0
let fresh_list_var () =
  let n = !list_var_counter in
  list_var_counter := n + 1;
  Printf.sprintf "$list_%d" n
%}

(* Tokens *)
%token <string> IDENT
%token <int> INT
%token <string> STRING
%token TRUE FALSE
%token LET IN FN TOOL EXEC MATCH OK ERR IF THEN ELSE
%token MAP FILTER FOLD TRAVERSE USE
%token TUNIT TBOOL TINT TSTRING TLIST TRESULT TLINEAR
%token PURE READ WRITE NETWORK
%token LPAREN RPAREN LBRACE RBRACE LBRACKET RBRACKET
%token COMMA DOT COLON SEMI EQ ARROW EFFARROW_L EFFARROW_R FATARROW PIPE BANG LANGLE RANGLE
%token PLUS MINUS STAR SLASH EQEQ NEQ LE GE AND OR
%token EOF

(* Precedence and associativity - lowest to highest *)
%right ARROW EFFARROW_R
%left OR
%left AND
%left EQEQ NEQ
%left LANGLE RANGLE LE GE
%left PLUS MINUS
%left STAR SLASH
%left DOT

%start <Syntax.program> program
%start <Syntax.term> term_only

%%

program:
  | tools = list(tool_decl); body = term; EOF
    { list_var_counter := 0; { tools; body } }

tool_decl:
  | TOOL; name = IDENT; COLON; input = primary_ty; EFFARROW_L; effs = eff_list; EFFARROW_R; output = ty; SEMI
    {
      let loc = make_loc $startpos $endpos in
      {
        tool_name = name;
        tool_loc = loc;
        input_ty = input;
        output_ty = output;
        tool_effect = effs;
      }
    }

(* Effect list without braces - used inside -{...}->
   Pure is NOT an effect — it means the empty set.
   -{Pure}-> and -{}-> both produce Effects.empty.
   Mixing Pure with real effects (e.g., -{Pure, Read}->) is a parse error
   since it's contradictory. *)
eff_list:
  | PURE
    { Effects.empty }
  | effs = separated_list(COMMA, real_eff)
    { Effects.of_list effs }

real_eff:
  | READ    { Effects.Read }
  | WRITE   { Effects.Write }
  | NETWORK { Effects.Network }

term_only:
  | t = term; EOF { list_var_counter := 0; t }

term:
  | t = app_term { t }
  | FN; x = IDENT; COLON; ty = ty; FATARROW; body = term
    {
      let loc = make_loc $startpos $endpos in
      Lam (loc, x, ty, body)
    }
  | LET; x = IDENT; EQ; bound = term; IN; body = term
    {
      let loc = make_loc $startpos $endpos in
      Let (loc, x, bound, body)
    }
  | MATCH; scrut = scrutinee_term; LBRACE;
    OK; LPAREN; ok_var = IDENT; RPAREN; FATARROW; ok_branch = match_branch; COMMA;
    ERR; LPAREN; err_var = IDENT; RPAREN; FATARROW; err_branch = match_branch;
    RBRACE
    {
      let loc = make_loc $startpos $endpos in
      Match (loc, scrut, ok_var, ok_branch, err_var, err_branch)
    }
  | USE; resource = app_term; IN; body = term
    {
      let loc = make_loc $startpos $endpos in
      Use (loc, resource, body)
    }
  | IF; cond = app_term; THEN; then_branch = term; ELSE; else_branch = term
    {
      let loc = make_loc $startpos $endpos in
      If (loc, cond, then_branch, else_branch)
    }

(* Match branches - like term but doesn't start with application that could consume the comma/brace *)
match_branch:
  | t = match_branch_app { t }
  | FN; x = IDENT; COLON; ty = ty; FATARROW; body = match_branch
    {
      let loc = make_loc $startpos $endpos in
      Lam (loc, x, ty, body)
    }
  | LET; x = IDENT; EQ; bound = term; IN; body = match_branch
    {
      let loc = make_loc $startpos $endpos in
      Let (loc, x, bound, body)
    }
  | MATCH; scrut = scrutinee_term; LBRACE;
    OK; LPAREN; ok_var = IDENT; RPAREN; FATARROW; ok_b = match_branch; COMMA;
    ERR; LPAREN; err_var = IDENT; RPAREN; FATARROW; err_b = match_branch;
    RBRACE
    {
      let loc = make_loc $startpos $endpos in
      Match (loc, scrut, ok_var, ok_b, err_var, err_b)
    }
  | USE; resource = app_term; IN; body = match_branch
    {
      let loc = make_loc $startpos $endpos in
      Use (loc, resource, body)
    }
  | IF; cond = app_term; THEN; then_branch = match_branch; ELSE; else_branch = match_branch
    {
      let loc = make_loc $startpos $endpos in
      If (loc, cond, then_branch, else_branch)
    }

match_branch_app:
  | t = proj_term { t }
  | EXEC; tool = proj_term; arg = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Exec (loc, tool, arg)
    }
  | MAP; f = proj_term; xs = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Map (loc, f, xs)
    }
  | FILTER; p = proj_term; xs = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Filter (loc, p, xs)
    }
  | FOLD; f = proj_term; init = proj_term; xs = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Fold (loc, f, init, xs)
    }
  | TRAVERSE; f = proj_term; xs = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Traverse (loc, f, xs)
    }
  | OK; t = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Ok (loc, t)
    }
  | ERR; t = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Err (loc, t)
    }
  | f = proj_term; arg = proj_term
    {
      let loc = make_loc $startpos $endpos in
      App (loc, f, arg)
    }

(* scrutinee_term: like app_term but NO general function application (f arg).
   This prevents `match x { ... }` from parsing `x {...}` as an application.
   Use parens for general application as scrutinee: `match (f x) { ... }` *)
scrutinee_term:
  | t = proj_term { t }
  | EXEC; tool = proj_term; arg = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Exec (loc, tool, arg)
    }
  | MAP; f = proj_term; xs = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Map (loc, f, xs)
    }
  | FILTER; p = proj_term; xs = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Filter (loc, p, xs)
    }
  | FOLD; f = proj_term; init = proj_term; xs = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Fold (loc, f, init, xs)
    }
  | TRAVERSE; f = proj_term; xs = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Traverse (loc, f, xs)
    }
  | OK; t = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Ok (loc, t)
    }
  | ERR; t = proj_term
    {
      let loc = make_loc $startpos $endpos in
      Err (loc, t)
    }

app_term:
  | t = scrutinee_term { t }
  | f = proj_term; arg = proj_term
    {
      let loc = make_loc $startpos $endpos in
      App (loc, f, arg)
    }

proj_term:
  | t = atom_term { t }
  | t = proj_term; DOT; field = IDENT
    {
      let loc = make_loc $startpos $endpos in
      Proj (loc, t, field)
    }
  (* Arithmetic operators *)
  | t1 = proj_term; PLUS; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Add, t2)
    }
  | t1 = proj_term; MINUS; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Sub, t2)
    }
  | t1 = proj_term; STAR; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Mul, t2)
    }
  | t1 = proj_term; SLASH; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Div, t2)
    }
  (* Comparison operators *)
  | t1 = proj_term; EQEQ; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Eq, t2)
    }
  | t1 = proj_term; NEQ; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Neq, t2)
    }
  | t1 = proj_term; LANGLE; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Lt, t2)
    }
  | t1 = proj_term; RANGLE; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Gt, t2)
    }
  | t1 = proj_term; LE; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Le, t2)
    }
  | t1 = proj_term; GE; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Ge, t2)
    }
  (* Logical operators *)
  | t1 = proj_term; AND; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, And, t2)
    }
  | t1 = proj_term; OR; t2 = proj_term
    {
      let loc = make_loc $startpos $endpos in
      BinOp (loc, t1, Or, t2)
    }

atom_term:
  | LPAREN; RPAREN
    {
      let loc = make_loc $startpos $endpos in
      Unit loc
    }
  | TRUE
    {
      let loc = make_loc $startpos $endpos in
      Bool (loc, true)
    }
  | FALSE
    {
      let loc = make_loc $startpos $endpos in
      Bool (loc, false)
    }
  | n = INT
    {
      let loc = make_loc $startpos $endpos in
      Int (loc, n)
    }
  | s = STRING
    {
      let loc = make_loc $startpos $endpos in
      String (loc, s)
    }
  | x = IDENT
    {
      let loc = make_loc $startpos $endpos in
      Var (loc, x)
    }
  | TOOL; name = IDENT
    {
      let loc = make_loc $startpos $endpos in
      Tool (loc, name)
    }
  | LBRACE; fields = separated_list(COMMA, record_field); RBRACE
    {
      let loc = make_loc $startpos $endpos in
      Record (loc, fields)
    }
  | LBRACKET; RBRACKET; COLON; ty = ty
    {
      let loc = make_loc $startpos $endpos in
      Nil (loc, ty)
    }
  | LBRACKET; head = term; PIPE; tail = term; RBRACKET
    {
      let loc = make_loc $startpos $endpos in
      Cons (loc, head, tail)
    }
  | LBRACKET; elems = separated_nonempty_list(COMMA, term); RBRACKET
    {
      let loc = make_loc $startpos $endpos in
      (* Desugar [a, b, c] to [a | [b | [c | []:T]]]
         Each list literal gets a fresh type variable for its nil-terminator
         so that distinct lists don't accidentally share element types. *)
      let nil_ty = TVar (fresh_list_var ()) in
      let rec build_list = function
        | [x] -> Cons (loc, x, Nil (loc, nil_ty))
        | x :: rest -> Cons (loc, x, build_list rest)
        | [] -> Nil (loc, nil_ty)  (* unreachable: nonempty_list *)
      in
      build_list elems
    }
  | LPAREN; t = term; RPAREN { t }

record_field:
  | name = IDENT; EQ; value = term { (name, value) }

(* Types *)
ty:
  | t = arrow_ty { t }

arrow_ty:
  | t1 = primary_ty; ARROW; t2 = arrow_ty
    { TArrow (t1, Effects.empty, t2) }
  | t1 = primary_ty; EFFARROW_L; eff = eff_list; EFFARROW_R; t2 = arrow_ty
    { TArrow (t1, eff, t2) }
  | t = primary_ty { t }

primary_ty:
  | t = atom_ty { t }
  | TLIST; t = atom_ty
    { TList t }
  | TRESULT; LANGLE; ok = ty; COMMA; err = ty; RANGLE
    { TResult (ok, err) }
  | TLINEAR; t = atom_ty
    { TLinear t }
  | BANG; t = atom_ty
    { TLinear t }

atom_ty:
  | TUNIT { TUnit }
  | TBOOL { TBool }
  | TINT { TInt }
  | TSTRING { TString }
  | LBRACE; fields = separated_list(COMMA, ty_field); RBRACE
    {
      let row = List.fold_right
        (fun (name, ty) acc -> RExtend (name, ty, acc))
        fields REmpty
      in
      TRecord row
    }
  | name = IDENT { TVar name }
  | LPAREN; t = ty; RPAREN { t }

ty_field:
  | name = IDENT; COLON; ty = ty { (name, ty) }
