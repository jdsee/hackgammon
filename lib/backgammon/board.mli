open Base

type t [@@deriving show, equal]

val init : unit -> t
val get : t -> int -> dir:Direction.t -> Point.t Or_error.t
val set : t -> int -> Point.t -> dir:Direction.t -> unit
val can_move : t -> int -> int -> dir:Direction.t -> bool
val legal_moves : t -> Dice.t -> dir:Direction.t -> (int, int list) List.Assoc.t
