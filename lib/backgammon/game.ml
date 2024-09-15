open Base

type active_game =
  { board : Board.t;
    curr_player : Direction.t;
    curr_dice : (int * int) option
  }
[@@deriving show]

type win =
  | Standard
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
  | Pending
  | Active of active_game
  | Completed of
      { win : win;
        winner : Direction.t;
        board : Board.t
      }
[@@deriving show]

let init () = Pending

let curr_board game =
  match game with
  | Pending -> Board.init ()
  | Active { board; _ } -> board
  | Completed { board; _ } -> board
;;

let roll game _direction =
  match game with
  | Pending ->
    (* Make single roll and return active game? or maybe we need to wait for opponents roll *)
    failwith "TODO: roll not yet implemented"
  | Active _ -> failwith "TODO: roll not yet implemented"
  | Completed _ -> failwith "TODO: roll not yet implemented"
;;

let move game ~src ~dest =
  let { board; curr_player; _ } = game in
  let src_point = Board.point board src curr_player in
  let dest_point = Board.point board dest curr_player in
  let new_src =
    match src_point with
    | Point.Open -> failwith "Can't move from open point"
    | (Point.Blot owner | Point.Closed { owner; _ })
      when not (Direction.equal curr_player owner) ->
      failwith "Can't move checker from inactive player"
    | Point.Blot _ -> Point.Open
    | Point.Closed { owner; count } ->
      if count > 1
      then Point.Closed { owner; count = count - 1 }
      else Point.Blot owner
  in
  let action, new_dest =
    match dest_point with
    | Point.Closed { owner; _ } when not (Direction.equal curr_player owner) ->
      failwith "Can't move to opponents point"
    | Point.Closed { owner; count } ->
      Stack, Point.Closed { owner; count = count + 1 }
    | Point.Blot owner when Direction.equal curr_player owner ->
      Cover, Point.Closed { owner = curr_player; count = 2 }
    | Point.Blot _ -> Hit, Point.Blot curr_player
    | Point.Open -> Slot, Point.Blot curr_player
  in
  Board.set board src new_src ~direction:curr_player;
  Board.set board dest new_dest ~direction:curr_player;
  action, game
;;
