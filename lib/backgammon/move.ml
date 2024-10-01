open Base

module Action = struct
  type t =
    | Stack
    | Cover
    | Hit
    | Slot
    | Bear_off
    | Re_enter of t
  [@@deriving show, equal]
end

type t =
  { src : int;
    roll : Dice.Single.t;
    action : Action.t;
    direction : Direction.t
  }
[@@deriving show, equal]
