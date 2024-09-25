open Base
open Hkgm_std

type win =
  | Single
  | Gammon
  | Backgammon
[@@deriving show]

type move_options = int * int list [@@deriving show]

type pending_move =
  { direction : Direction.t;
    options : move_options Cyclic_list.t;
    dice : Dice.t
  }
[@@deriving show]

(* TODO: Decide if this is needed *)
type opening_roll =
  { cw : Dice.single option;
    ccw : Dice.single option
  }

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
  | Pending_move { dice = Unplayed (d1, d2); _ } -> Some d1, Some d2
  | Pending_move { dice = Partially_played { unplayed; _ }; _ } ->
    Some unplayed, None
  | _ -> None, None
;;

let curr_direction game =
  match game.state with
  | Pending_roll direction | Pending_move { direction; _ } -> Some direction
  | _ -> None
;;

let legal_moves game dice ~dir =
  Board.legal_moves game.board dice ~dir |> Cyclic_list.of_list
;;

let make_pending_move game d1 d2 ~dir =
  let dice = Dice.Unplayed (d1, d2) in
  (* TODO: Consider dropping redundant list and constructing Cyclic_list right away *)
  let options = legal_moves game dice ~dir in
  { game with state = Pending_move { direction = dir; options; dice } }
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
      make_pending_move game oppenents_roll players_roll ~dir:starting_player)
  | Pending_roll direction ->
    let d1, d2 = Dice.(roll_one (), roll_one ()) in
    make_pending_move game d1 d2 ~dir:direction
  | Pending_move _ ->
    failwith "Rolling twice is illegal: last roll must be played"
  | Completed _ -> failwith "Can't roll in completed game"
;;

(* TODO: Use result instead of exceptions *)
let move game ~src ~dest =
  match game.state with
  | Pending_move { direction = dir; dice; _ } ->
    let open Or_error.Let_syntax in
    let%map move, board = Board.move game.board ~src ~dest ~dir in
    let state =
      match dice with
      | Unplayed (d1, d2) ->
        let distance = abs (dest - src) in
        let played, unplayed = if d1 = distance then d1, d2 else d2, d1 in
        let dice = Dice.Partially_played { played; unplayed } in
        let options = legal_moves game dice ~dir in
        Pending_move { direction = dir; dice; options }
      | Partially_played _ -> Pending_roll (Direction.reverse dir)
    in
    move.action, { board; state; history = move :: game.history }
  | _ -> failwith "Moves are only allowed after rolling the dice"
;;
