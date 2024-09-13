open Base

module Direction = struct
  type t = CW | CCW [@@deriving equal]

  let pp fmt = function CW -> Fmt.pf fmt "◯" | CCW -> Fmt.pf fmt "●"
end

module Point = struct
  type t =
    | Open
    | Blot of Direction.t
    | Closed of { owner : Direction.t; count : int }
  [@@deriving equal]

  let pp fmt = function
    | Open -> Fmt.pf fmt "   "
    | Blot dir -> Fmt.pf fmt "-%a-" Direction.pp dir
    | Closed { owner; count } -> Fmt.pf fmt "%a:%d" Direction.pp owner count
end

module Board = struct
  type t = Point.t array [@@deriving show, equal]

  let total_points = 24

  let translate_index pos ~direction =
    match direction with Direction.CW -> pos - 1 | CCW -> total_points - pos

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

  let _points (board : t) : Point.t array = board

  let point board pos direction =
    let i = translate_index pos ~direction in
    Array.get board i

  let quadrants board direction =
    let board =
      match direction with Direction.CW -> board | CCW -> Array.rev board
    in
    ( Array.sub board ~len:6 ~pos:0,
      Array.sub board ~len:6 ~pos:6,
      Array.sub board ~len:6 ~pos:12,
      Array.sub board ~len:6 ~pos:18 )

  let set board pos direction point =
    let i = translate_index pos ~direction in
    Array.set board i point;
    board
end

let render_board board direction =
  (*
     CW:
     Q4 (rev) | Q3 (rev)
     Q1       | Q2

     CCW:
     Q3       | Q4
     Q2 (rev) | Q1 (rev)
  *)
  let q1, q2, q3, q4 = Board.quadrants board direction in
  let tl, tr, bl, br =
    match direction with
    | CW -> (Array.rev q4, Array.rev q3, q1, q2)
    | CCW -> (q3, q4, Array.rev q2, Array.rev q1)
  in
  let inc_range = List.range ~stop:`inclusive in
  let _tl_nrs =
    match direction with
    | CW ->
        ( inc_range 13 18,
          inc_range 19 24,
          inc_range 12 7 ~stride:(-1),
          inc_range 6 1 ~stride:(-1) )
    | CCW ->
        ( inc_range 13 18,
          inc_range 19 24,
          inc_range 12 7 ~stride:(-1),
          inc_range 6 1 ~stride:(-1) )
  in
  let _tr_nrs = List.range 7 12 ~stop:`inclusive in
  let _bl_nrs = List.range 13 18 ~stop:`inclusive in
  let _br_nrs = List.range 19 24 ~stop:`inclusive in
  Fmt.str
    {|
-----------------------------------------------------------------------
 13    14    15    16    17    18   |  19    20    21    22    23    24
 %a  |  %a




-----------------------------------------------------------------------




 %a  |  %a
 12    11    10     9     8     7   |   6     5     4     3     2     1
-----------------------------------------------------------------------
|}
    (Fmt.array ~sep:(Fmt.any "   ") Point.pp)
    tl
    (Fmt.array ~sep:(Fmt.any "   ") Point.pp)
    tr
    (Fmt.array ~sep:(Fmt.any "   ") Point.pp)
    bl
    (Fmt.array ~sep:(Fmt.any "   ") Point.pp)
    br
