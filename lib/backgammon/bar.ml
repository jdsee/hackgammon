open Base

type t =
  { cw : int;
    ccw : int
  }
[@@deriving show, equal]

let get bar ~dir =
  match dir with
  | Direction.CW -> bar.cw
  | CCW -> bar.ccw
;;

let must_re_enter bar ~dir =
  match dir with
  | Direction.CW -> bar.cw > 0
  | CCW -> bar.ccw > 0
;;

let re_entry_pos_of roll =
  let total_points = 24 in
  total_points - roll + 1
;;

let re_entry_moves get_point dice ~dir =
  let open Option.Monad_infix in
  let keep_legal_plays roll =
    roll
    |> re_entry_pos_of
    |> get_point
    |> Result.ok
    >>= function
    | Point.Closed { owner; _ } when Direction.(owner != dir) -> None
    | _ -> Some (0, roll)
  in
  dice |> List.filter_map ~f:keep_legal_plays
;;

let hit bar ~dir =
  match Direction.rev dir with
  | CW -> { bar with cw = bar.cw + 1 }
  | CCW -> { bar with ccw = bar.ccw + 1 }
;;

let re_enter bar ~dir =
  match dir with
  | Direction.CW -> { bar with cw = bar.cw - 1 }
  | CCW -> { bar with ccw = bar.ccw - 1 }
;;

let comeback_shot bar ~dir =
  match dir with
  | Direction.CW -> { cw = bar.cw - 1; ccw = bar.ccw + 1 }
  | CCW -> { cw = bar.cw + 1; ccw = bar.ccw - 1 }
;;

let update bar ~dir = function
  | Move.Action.Hit -> hit bar ~dir
  | Re_enter Hit -> comeback_shot bar ~dir
  | Re_enter _ -> re_enter bar ~dir
  | _ -> bar
;;
