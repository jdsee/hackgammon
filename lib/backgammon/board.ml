open Base

type bar =
  { cw : int;
    ccw : int
  }
[@@deriving show, equal]

type t =
  { points : Point.t array;
    bar : bar
  }
[@@deriving show, equal]

let total_points = 24

let pos_to_index pos = function
  | Direction.CW -> pos - 1
  | CCW -> total_points - pos
;;

let index_to_pos i = function
  | Direction.CW -> i + 1
  | CCW -> total_points - i
;;

let init () : t =
  let open Point in
  let points =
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
  in
  { points; bar = { cw = 0; ccw = 0 } }
;;

let get board pos ~dir =
  let i = pos_to_index pos dir in
  if 0 <= i && i <= 23
  then Array.get board.points i |> Ok
  else Or_error.errorf "Point %d not on board" pos
;;

let set board pos point ~dir =
  let i = pos_to_index pos dir in
  Array.set board i point
;;

let can_move board src dest ~dir =
  let open Point in
  let point = get board ~dir in
  match point src, point dest with
  | Error _, _ | _, Error _ -> false
  | Ok src_point, Ok dest_point ->
    (match src_point, dest_point with
     | _, Open | _, Blot _ -> true
     | src_point, Closed { owner = dest_owner; _ } ->
       let src_owner = Point.owner_of src_point in
       src_owner
       |> Option.map ~f:(Direction.equal dest_owner)
       |> Option.value ~default:false)
;;

let legal_moves board (dice : Dice.t) ~dir =
  let keep_legal src d =
    let dest = src - d in
    let move_possible = can_move board src dest ~dir in
    Option.some_if move_possible (src, dest)
  in
  let accessible_destinations i = function
    | (Point.Blot owner | Closed { owner; _ }) when Direction.(owner == dir) ->
      let src = index_to_pos i dir in
      Dice.unplayed dice |> List.filter_map ~f:(keep_legal src)
    | _ -> []
  in
  board.points
  |> Array.to_list
  |> List.concat_mapi ~f:accessible_destinations
  |> List.Assoc.sort_and_group ~compare:Int.compare
;;

let move board ~src ~dest ~dir =
  let ( let* ) x f = Or_error.bind x ~f in
  let* src_point = get board src ~dir in
  let* dest_point = get board dest ~dir in
  let* new_src =
    match src_point with
    | Point.Open -> Or_error.errorf "Can't move from open point"
    | (Blot owner | Closed { owner; _ }) when not Direction.(dir == owner) ->
      Or_error.errorf "Can't move checker from inactive player"
    | Blot _ -> Ok Point.Open
    | Closed { owner; count } ->
      if count > 1
      then Ok (Point.Closed { owner; count = count - 1 })
      else Ok (Point.Blot owner)
  in
  let* action, new_dest =
    match dest_point with
    | Closed { owner; _ } when not Direction.(dir == owner) ->
      Or_error.errorf "Can't move to opponents point"
    | Closed { owner; count } ->
      Ok (Move.Stack, Point.Closed { owner; count = count + 1 })
    | Blot owner when Direction.equal dir owner ->
      Ok (Move.Cover, Point.Closed { owner = dir; count = 2 })
    | Blot _ -> Ok (Hit, Point.Blot dir)
    | Open -> Ok (Slot, Point.Blot dir)
  in
  let opponent_dir = Direction.reverse dir in
  let bar =
    match action, opponent_dir with
    | Hit, CW -> { board.bar with cw = board.bar.cw + 1 }
    | Hit, CCW -> { board.bar with ccw = board.bar.ccw + 1 }
    | _ -> board.bar
  in
  let move : Move.t = { src; dest; action; direction = dir } in
  set board.points src new_src ~dir;
  set board.points dest new_dest ~dir;
  Ok (move, { board with bar })
;;
