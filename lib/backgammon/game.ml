open Base

type active_game =
  { board : Board.t;
    direction : Direction.t;
    curr_dice : (int * int) option
  }
[@@deriving show]

type win =
  | Single
  | Gammon
  | Backgammon
[@@deriving show]

type move_action =
  | Stack
  | Cover
  | Hit
  | Slot
[@@deriving show]

type t =
  | Pending of int option
  | Active of active_game
  | Completed of
      { win : win;
        winner : Direction.t;
        board : Board.t
      }
[@@deriving show]

let init () = Pending None

let curr_board = function
  | Pending _ -> Board.init ()
  | Active { board; _ } -> board
  | Completed { board; _ } -> board
;;

let curr_dice = function
  | Pending (Some d) -> Some d, None
  | Active { curr_dice = Some (d1, d2); _ } -> Some d1, Some d2
  | _ -> None, None
;;

let curr_direction = function
  | Active { direction; _ } -> Some direction
  | _ -> None
;;

let legal_moves { curr_dice; board; direction; _ } =
  match curr_dice with
  | None -> []
  | Some dice -> Board.legal_moves board dice ~dir:direction
;;

let roll game player =
  match game with
  | Pending None -> Dice.roll_one () |> Some |> Pending
  | Pending (Some oppenents_roll) ->
    let players_roll = Dice.roll_one () in
    if players_roll = oppenents_roll
    then Pending None
    else (
      let starting_player =
        if players_roll > oppenents_roll
        then player
        else Direction.reverse player
      in
      Active
        { board = Board.init ();
          direction = starting_player;
          curr_dice = Some (oppenents_roll, players_roll)
        })
  | Active ({ curr_dice = None; _ } as game) ->
    let roll = Dice.roll_two () in
    Active { game with curr_dice = Some roll }
  | Active { curr_dice = Some _; _ } ->
    failwith "Rolling twice is illegal: last roll must be played"
  | Completed _ -> failwith "Can't roll in completed game"
;;

(* TODO: Use result instead of exceptions *)
let move game ~src ~dest =
  let ( let* ) x f = Or_error.bind x ~f in
  let { board; direction = dir; _ } = game in
  let* src_point = Board.get board src ~dir in
  let* dest_point = Board.get board dest ~dir in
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
      Stack, Point.Closed { owner; count = count + 1 }
    | Blot owner when Direction.equal dir owner ->
      Cover, Point.Closed { owner = dir; count = 2 }
    | Blot _ -> Hit, Point.Blot dir
    | Open -> Slot, Point.Blot dir
  in
  (* TODO: Mutating the board should only be done in Board module *)
  Board.set board src new_src ~dir;
  Board.set board dest new_dest ~dir;
  Ok (action, game)
;;
