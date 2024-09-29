module Action = struct
  type t =
    | Stack
    | Cover
    | Hit
    | Slot
    | Bear_off
    | Re_enter of t
  [@@deriving show]
end

type t =
  { src : int;
    dest : int;
    action : Action.t;
    direction : Direction.t
  }
[@@deriving show]
