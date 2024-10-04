open Base

type pos = int [@@deriving show, equal]
type src = pos [@@deriving show, equal]
type dest = pos [@@deriving show, equal]
type move_option = src * Dice.Single.t [@@deriving show, equal]
type t [@@deriving show, equal]

val init : unit -> t
val get : t -> pos -> dir:Direction.t -> Point.t Or_error.t
val bar : t -> Bar.t
val can_move : t -> src -> dest -> dir:Direction.t -> bool
val legal_moves : t -> Dice.t -> dir:Direction.t -> move_option list

val move
  :  t ->
  src:src ->
  roll:Dice.Single.t ->
  dir:Direction.t ->
  (Move.t * t) Or_error.t

val undo_move : t -> Move.t -> t
