open Base

type t = Point.t array [@@deriving show, equal]

let total_points = 24

let translate_index pos ~direction =
  match direction with
  | Direction.CW -> pos - 1
  | CCW -> total_points - pos
;;

let init () : t =
  let open Point in
  Array.init total_points ~f:(function
    | 0 -> Closed { owner = CCW; count = 2 }
    | 5 -> Closed { owner = CW; count = 5 }
    | 7 -> Closed { owner = CW; count = 3 }
    | 11 -> Closed { owner = CCW; count = 5 }
    | 12 -> Closed { owner = CW; count = 5 }
    | 16 -> Closed { owner = CCW; count = 3 }
    | 18 -> Closed { owner = CCW; count = 5 }
    | 23 -> Closed { owner = CW; count = 2 }
    | _ -> Open)
;;

let _points (board : t) : Point.t array = board

let point board pos direction =
  let i = translate_index pos ~direction in
  Array.get board i
;;

let quadrant_positions = function
  | Direction.CW ->
    (* TODO: this is CCW *)
    ( [ 13; 14; 15; 16; 17; 18 ],
      [ 19; 20; 21; 22; 23; 24 ],
      [ 12; 11; 10; 9; 8; 7 ],
      [ 6; 5; 4; 3; 2; 1 ] )
  | CCW ->
    ( (* List.range ~stop:`inclusive ~stride:(-1) 18 13 *)
      [ 13; 14; 15; 16; 17; 18 ],
      (* top-left *)
      [ 19; 20; 21; 22; 23; 24 ],
      (* top-right *)
      [ 12; 11; 10; 9; 8; 7 ],
      (* bottom-left *)
      [ 6; 5; 4; 3; 2; 1 ] (* bottom-right *) )
;;

let quadrants board direction =
  let board =
    match direction with
    | Direction.CW -> board
    | CCW -> Array.rev board
  in
  ( Array.sub board ~len:6 ~pos:0,
    Array.sub board ~len:6 ~pos:6,
    Array.sub board ~len:6 ~pos:12,
    Array.sub board ~len:6 ~pos:18 )
;;

let set board pos direction point =
  let i = translate_index pos ~direction in
  Array.set board i point;
  board
;;
