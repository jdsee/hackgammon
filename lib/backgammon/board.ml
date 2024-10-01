open Base
open Hkgm_std

type t =
  { points : Point.t array;
    bar : Bar.t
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

let bar board = board.bar

let can_move board src dest ~dir =
  let open Let_syntax.Option in
  let open Option.Monad_infix in
  let point = get board ~dir in
  Or_error.both (point src) (point dest)
  |> Or_error.ok
  >>= (function
         | _, Open | _, Blot _ -> Some true
         | src_point, Closed { owner = dest_owner; _ } ->
           let+ src_owner = Point.owner_of src_point in
           Direction.(src_owner == dest_owner))
  |> Option.value ~default:false
;;

let is_owned_by board pos ~dir =
  get board pos ~dir
  |> Result.ok
  |> Option.bind ~f:Point.owner_of
  |> Option.map ~f:(Direction.equal dir)
  |> Option.value ~default:false
;;

let can_bear_off board src roll ~dir =
  if Bar.must_re_enter board.bar ~dir
  then false
  else (
    let last_checker =
      List.range total_points 1 ~stop:`inclusive ~stride:(-1)
      |> List.find ~f:(is_owned_by board ~dir)
      |> Option.value ~default:0
    in
    let all_checkers_home = last_checker <= 6 in
    let exact_bear_off = src = roll in
    let last_checker_bear_off = last_checker = src && last_checker = roll in
    all_checkers_home && (exact_bear_off || last_checker_bear_off))
;;

let legal_moves board dice ~dir =
  let get_point = get board ~dir in
  let to_potential_move src roll =
    let dest = src - roll in
    match get_point src, get_point dest with
    | Error _, _ -> None
    | _, Error _ ->
      if can_bear_off board src roll ~dir then Some (src, roll) else None
    | Ok src_point, Ok dest_point ->
      (match src_point, dest_point with
       | _, Blot _ | _, Open -> Some (src, roll)
       | Blot src_owner, Closed { owner = dest_owner; _ }
       | Closed { owner = src_owner; _ }, Closed { owner = dest_owner; _ }
         when Direction.(src_owner == dest_owner) -> Some (src, roll)
       | _ -> None)
  in
  let legal_moves_from i = function
    | (Point.Blot owner | Closed { owner; _ }) when Direction.(owner == dir) ->
      let src = index_to_pos i dir in
      dice |> List.filter_map ~f:(to_potential_move src)
    | _ -> []
  in
  if Bar.must_re_enter board.bar ~dir
  then Bar.re_entry_moves get_point dice ~dir
  else board.points |> Array.to_list |> List.concat_mapi ~f:legal_moves_from
;;

let move board ~src ~roll ~dir =
  let open Let_syntax.Or_error in
  let move_src src =
    let* src_point = get board src ~dir in
    match src_point with
    | Open -> Or_error.errorf "Can't move from open point"
    | (Blot owner | Closed { owner; _ }) when not Direction.(dir == owner) ->
      Or_error.errorf "Can't move checker from inactive player"
    | Blot _ -> Ok Point.Open
    | Closed { owner; count } ->
      if count > 2
      then Ok (Point.Closed { owner; count = count - 1 })
      else Ok (Point.Blot owner)
  in
  let move_dest dest =
    let* dest_point = get board dest ~dir in
    match dest_point with
    | Closed { owner; _ } when not Direction.(dir == owner) ->
      Or_error.errorf "Can't move to opponents point"
    | Closed { owner; count } ->
      Ok (Move.Action.Stack, Point.Closed { owner; count = count + 1 })
    | Blot owner when Direction.equal dir owner ->
      Ok (Cover, Point.Closed { owner = dir; count = 2 })
    | Blot _ -> Ok (Hit, Point.Blot dir)
    | Open -> Ok (Slot, Point.Blot dir)
  in
  let commit moves =
    moves
    |> List.filter_opt
    |> List.iter ~f:(fun (pos, point) -> set board.points pos point ~dir)
  in
  let action, src_move, dest_move =
    let bearing_off = can_bear_off board src roll ~dir in
    let re_entering = src = 0 in
    if bearing_off
    then (
      let new_src = move_src src |> Or_error.ok_exn in
      Move.Action.Bear_off, Some (src, new_src), None)
    else if re_entering
    then (
      let dest = Bar.re_entry_pos_of roll in
      let action, new_dest = move_dest dest |> Or_error.ok_exn in
      Re_enter action, None, Some (dest, new_dest))
    else (
      let dest = src - roll in
      let new_src = move_src src |> Or_error.ok_exn in
      let action, new_dest = move_dest dest |> Or_error.ok_exn in
      action, Some (src, new_src), Some (dest, new_dest))
  in
  commit [ src_move; dest_move ];
  let bar = Bar.update board.bar action ~dir in
  let move : Move.t = { src; roll; action; direction = dir } in
  Ok (move, { board with bar })
;;
