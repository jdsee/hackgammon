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

type prev_point = (int * Point.t) option [@@deriving show, equal]

type t =
  { prev_src : prev_point;
    prev_dest : prev_point;
    roll : Dice.Single.t;
    action : Action.t;
    direction : Direction.t
  }
[@@deriving show, equal]

let make (src, prev_src_point) (dest, prev_dest_point) roll action ~dir =
  let prev_src = Option.both src prev_src_point in
  let prev_dest = Option.both dest prev_dest_point in
  { prev_src; prev_dest; roll; action; direction = dir }
;;
