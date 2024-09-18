open Base

type win =
  | Single
  | Gammon
  | Backgammon
[@@deriving show]

type pending_move =
  { direction : Direction.t;
    curr_dice : Dice.double
  }
[@@deriving show]

type opening =
  | Await_first
  | Await_second of Dice.single
[@@deriving show]

type state =
  | Opening of opening
  | Pending_roll of Direction.t
  | Pending_move of pending_move
  | Completed of
      { win : win;
        winner : Direction.t
      }
[@@deriving show]

type t =
  { board : Board.t;
    state : state;
    history : Move.t list
  }

let init () =
  { board = Board.init (); state = Opening Await_first; history = [] }
;;

let curr_dice game =
  match game.state with
  | Opening (Await_second d) -> Some d, None
  | Pending_move { curr_dice = d1, d2; _ } -> Some d1, Some d2
  | _ -> None, None
;;

let curr_direction game =
  match game.state with
  | Pending_roll direction | Pending_move { direction; _ } -> Some direction
  | _ -> None
;;

let legal_moves game =
  match game.state with
  | Pending_move { curr_dice; direction; _ } ->
    Board.legal_moves game.board curr_dice ~dir:direction
  | _ -> []
;;

let roll game player =
  match game.state with
  | Opening Await_first ->
    let roll = Dice.roll_one () in
    { game with state = Opening (Await_second roll) }
  | Opening (Await_second oppenents_roll) ->
    let players_roll = Dice.roll_one () in
    if players_roll = oppenents_roll
    then { game with state = Opening Await_first }
    else (
      let starting_player =
        if players_roll > oppenents_roll
        then player
        else Direction.reverse player
      in
      { game with
        state =
          Pending_move
            { direction = starting_player;
              curr_dice = oppenents_roll, players_roll
            }
      })
  | Pending_roll direction ->
    let curr_dice = Dice.roll_two () in
    { game with state = Pending_move { direction; curr_dice } }
  | Pending_move _ ->
    failwith "Rolling twice is illegal: last roll must be played"
  | Completed _ -> failwith "Can't roll in completed game"
;;

(* TODO: Use result instead of exceptions *)
let move game ~src ~dest =
  match game.state with
  | Pending_move { direction = dir; _ } ->
    let open Or_error.Monad_infix in
    Board.move game.board ~src ~dest ~dir
    >>| fun move ->
    ( move.action,
      { game with
        state = Direction.reverse dir |> Pending_roll;
        history = move :: game.history
      } )
  | _ -> failwith "Moves are only allowed after rolling the dice"
;;
