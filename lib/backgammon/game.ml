open Base
open Hkgm_std

type win =
  | Single
  | Gammon
  | Backgammon
[@@deriving show, equal]

module State = struct
  type opening =
    | Await_first
    | Await_second of Dice.Single.t
  [@@deriving show, equal]

  type t =
    | Opening of opening
    | Pending_roll of Direction.t
    | Pending_turn_completion of Direction.t
    | Pending_move of
        { direction : Direction.t;
          move_options : Board.move_option list;
          dice : Dice.t
        }
    | Completed of
        { win : win;
          winner : Direction.t
        }
  [@@deriving show, equal]

  let await_confirmation ~dir = Pending_turn_completion dir

  let await_move board dice ~dir =
    let move_options = Board.legal_moves board dice ~dir in
    match move_options with
    | [] -> await_confirmation ~dir
    | _ -> Pending_move { direction = dir; move_options; dice }
  ;;

  let switch_turn ~dir = Pending_roll (Direction.reverse dir)
end

type t =
  { board : Board.t;
    state : State.t;
    move_log : Move.t list
  }
[@@deriving show, equal]

let init () =
  { board = Board.init (); state = Opening Await_first; move_log = [] }
;;

let curr_dice game =
  match game.state with
  | Opening (Await_second d) -> [ d ]
  | Pending_move { dice; _ } -> dice
  | _ -> []
;;

let curr_direction game =
  match game.state with
  | Pending_roll direction
  | Pending_turn_completion direction
  | Pending_move { direction; _ } -> Some direction
  | Opening _ | Completed _ -> None
;;

let curr_move_options game =
  match game.state with
  | Pending_move { move_options; _ } -> move_options
  | _ -> []
;;

let complete_turn game =
  match game.state with
  | Pending_turn_completion dir -> { game with state = State.switch_turn ~dir }
  | Pending_move _ ->
    failwith "Turn completion not allowed: all dice must be played."
  | Pending_roll _ ->
    failwith "Turn completion not allowed: dice weren't rolled yet."
  | Opening _ ->
    failwith "Turn completion not allowed: opening wasn't played yet."
  | Completed _ -> failwith "Turn completion not allowed: game is over."
;;

let roll game ~dir =
  match game.state with
  | Opening Await_first ->
    let roll = Dice.roll_single () in
    { game with state = Opening (Await_second roll) }
  | Opening (Await_second oppenents_roll) ->
    let players_roll = Dice.roll_single () in
    if players_roll = oppenents_roll
    then { game with state = Opening Await_first }
    else (
      let starting_player =
        if players_roll > oppenents_roll then dir else Direction.reverse dir
      in
      let dice = [ oppenents_roll; players_roll ] in
      let state = State.await_move game.board dice ~dir:starting_player in
      { game with state })
  | Pending_roll dir ->
    let dice = Dice.roll () in
    let state = State.await_move game.board dice ~dir in
    { game with state }
  | Pending_move _ | Pending_turn_completion _ ->
    failwith "Rolling twice is illegal: every valid roll must be played"
  | Completed _ -> failwith "Can't roll in completed game"
;;

(* TODO: Use result instead of exceptions *)
let move game ~src ~roll =
  Logs.debug (fun m -> m "Moving from %d with %d eyes" src roll);
  let open Let_syntax.Or_error in
  match game.state with
  | Pending_move { direction = dir; dice; _ } ->
    let+ move, board = Board.move game.board ~src ~roll ~dir in
    let dice = Dice.update dice roll in
    let state =
      match dice with
      | [] -> State.await_confirmation ~dir
      | unplayed -> State.await_move board unplayed ~dir
    in
    move.action, { board; state; move_log = move :: game.move_log }
  | _ -> failwith "Moves are only allowed after rolling the dice"
;;

let undo game =
  let open Let_syntax.Or_error in
  let* dice, dir =
    match game.state with
    | Pending_move { dice; direction; _ } -> Ok (dice, direction)
    | Pending_turn_completion direction -> Ok ([], direction)
    | state ->
      Or_error.error_string
        (Fmt.str
           "Undo not allowed: expected state 'Pending_move' but encountered: %a."
           State.pp
           state)
  in
  match game.move_log with
  | move :: move_log when Direction.(dir == move.direction) ->
    let board = Board.undo_move game.board move in
    let dice = move.roll :: dice in
    let state = State.await_move game.board dice ~dir in
    Ok { board; state; move_log }
  | _ :: _ ->
    Or_error.error_string "Undo not allowed: the turn has already changed."
  | _ -> Or_error.error_string "Undo not allowed: no moves have been made yet."
;;
