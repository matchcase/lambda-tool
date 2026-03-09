(** Typing context *)

module StringMap = Map.Make(String)

type t = {
  vars : Syntax.ty StringMap.t;
  tools : Syntax.tool_decl StringMap.t;
}

let show ctx =
  let var_strs = StringMap.bindings ctx.vars
    |> List.map (fun (name, ty) ->
      Printf.sprintf "%s : %s" name (Syntax.show_ty ty))
  in
  "{" ^ String.concat ", " var_strs ^ "}"

let pp fmt ctx = Format.fprintf fmt "%s" (show ctx)

let empty = {
  vars = StringMap.empty;
  tools = StringMap.empty;
}

let add name ty ctx =
  { ctx with vars = StringMap.add name ty ctx.vars }

let lookup name ctx =
  StringMap.find_opt name ctx.vars

(* Tool declarations *)

let add_tool decl ctx =
  { ctx with tools = StringMap.add decl.Syntax.tool_name decl ctx.tools }

let lookup_tool name ctx =
  StringMap.find_opt name ctx.tools
