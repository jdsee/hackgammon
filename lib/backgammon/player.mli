(* TODO: Drop this if not used *)
type t [@@deriving show, equal]

val of_direction : Direction.t -> t
val direction : t -> Direction.t
