(** Typing context for λ-Tool

    The context tracks:
    - Variable bindings and their types
    - Tool declarations

    Linearity is enforced via {!Syntax.count_linear_uses}, not context state. *)

(** The typing context *)
type t
[@@deriving show]

(** Empty context *)
val empty : t

(** Add a variable binding *)
val add : string -> Syntax.ty -> t -> t

(** Look up a variable's type *)
val lookup : string -> t -> Syntax.ty option

(** {2 Tool Declarations} *)

(** Add a tool declaration *)
val add_tool : Syntax.tool_decl -> t -> t

(** Look up a tool declaration *)
val lookup_tool : string -> t -> Syntax.tool_decl option
