open Base

type t [@@deriving show, equal]

val init : unit -> t
val get : t -> int -> dir:Direction.t -> Point.t Or_error.t
val can_move : t -> int -> int -> dir:Direction.t -> bool
val legal_moves : t -> Dice.t -> dir:Direction.t -> (int * int) list
val move : t -> src:int -> roll:int -> dir:Direction.t -> (Move.t * t) Or_error.t
val bar : t -> Bar.t
