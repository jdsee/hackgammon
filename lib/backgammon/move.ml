type action =
  | Stack
  | Cover
  | Hit
  | Slot
[@@deriving show]

type t =
  { src : int;
    dest : int;
    action : action
  }
[@@deriving show]
