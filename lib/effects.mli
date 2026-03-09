(** Effect system for λ-Tool

    Effects track what side effects a computation may perform.
    Pure is represented as the empty effect set, not as a variant.
    In syntax: [-{Pure}->] and [-{}->] both produce the empty set. *)

(** Individual effects *)
type eff =
  | Read     (** Read-only access to state *)
  | Write    (** May modify state *)
  | Network  (** May perform network I/O *)
[@@deriving show, eq, ord]

(** A set of effects *)
type t
[@@deriving show, eq]

(** The empty effect set (pure computation) *)
val empty : t

(** Singleton effect set *)
val singleton : eff -> t

(** Effect set from list *)
val of_list : eff list -> t

(** Union of two effect sets *)
val union : t -> t -> t

(** Check if first set is a subset of second *)
val subset : t -> t -> bool

(** Check if effect set contains a specific effect *)
val mem : eff -> t -> bool

(** Convert to list *)
val to_list : t -> eff list
