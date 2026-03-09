(** Effect system for λ-Tool *)

type eff =
  | Read
  | Write
  | Network
[@@deriving show, eq, ord]

module EffectSet = Set.Make(struct
  type t = eff
  let compare = compare_eff
end)

type t = EffectSet.t

let show es =
  let effs = EffectSet.elements es in
  "{" ^ String.concat ", " (List.map show_eff effs) ^ "}"

let pp fmt es = Format.fprintf fmt "%s" (show es)

let equal = EffectSet.equal

let empty = EffectSet.empty

let singleton = EffectSet.singleton

let of_list = EffectSet.of_list

let union = EffectSet.union

let subset = EffectSet.subset

let mem = EffectSet.mem

let to_list = EffectSet.elements
