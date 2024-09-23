open Base

type t = Point.t array [@@deriving show, equal]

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

let get board pos ~dir =
  let i = pos_to_index pos dir in
  if 0 <= i && i <= 23
  then Array.get board i |> Ok
  else Or_error.errorf "Point %d not on board" pos
;;

let set board pos point ~dir =
  let i = pos_to_index pos dir in
  Array.set board i point
;;

let can_move board src dest ~dir =
  let point = get board ~dir in
  match point src, point dest with
  | Error _, _ | _, Error _ -> false
  | Ok src_point, Ok dest_point ->
    (match Point.owner_of src_point, Point.owner_of dest_point with
     | Some src_owner, Some dest_owner -> Direction.equal src_owner dest_owner
     | Some _, None -> true
     | None, _ -> false)
;;

let legal_moves board (dice : Dice.t) ~dir =
  (* TODO: This might be more suitable to an imperative impl *)
  let d1, d2 = dice in
  board
  |> Array.to_list
  |> List.filter_mapi ~f:(fun i point ->
    match point with
    | (Point.Blot owner | Closed { owner; _ }) when Direction.equal owner dir ->
      let src = index_to_pos i dir in
      let keep_legal dest =
        Option.some_if (can_move board src dest ~dir) (src, dest)
      in
      [ keep_legal (src - d1); keep_legal (src - d2) ]
      |> List.filter_opt
      |> Some
    | _ -> None)
  |> List.concat_no_order
  |> List.Assoc.sort_and_group ~compare:Int.compare
;;

let move board ~src ~dest ~dir =
  let ( let* ) x f = Or_error.bind x ~f in
  let* src_point = get board src ~dir in
  let* dest_point = get board dest ~dir in
  let new_src =
    match src_point with
    | Point.Open -> failwith "Can't move from open point"
    | (Blot owner | Closed { owner; _ }) when not (Direction.equal dir owner) ->
      failwith "Can't move checker from inactive player"
    | Blot _ -> Point.Open
    | Closed { owner; count } ->
      if count > 1
      then Point.Closed { owner; count = count - 1 }
      else Point.Blot owner
  in
  let action, new_dest =
    match dest_point with
    | Closed { owner; _ } when not (Direction.equal dir owner) ->
      failwith "Can't move to opponents point"
    | Closed { owner; count } ->
      Move.Stack, Point.Closed { owner; count = count + 1 }
    | Blot owner when Direction.equal dir owner ->
      Move.Cover, Point.Closed { owner = dir; count = 2 }
    | Blot _ -> Hit, Point.Blot dir
    | Open -> Slot, Point.Blot dir
  in
  set board src new_src ~dir;
  set board dest new_dest ~dir;
  Ok ({ src; dest; action; direction = dir } : Move.t)
;;
