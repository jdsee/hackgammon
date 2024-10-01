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
    options : (int * int) list; (* TODO: Maybe Move_options is a better name *)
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
  | Await_second of Dice.Single.t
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
    move_log : Move.t list
  }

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
  | Pending_roll direction | Pending_move { direction; _ } -> Some direction
  | _ -> None
;;

let make_pending_move game dice ~dir =
  (* TODO: Consider constructing Cyclic_list right away *)
  let options = Board.legal_moves game.board dice ~dir in
  { game with state = Pending_move { direction = dir; options; dice } }
;;

let roll game player =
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
        if players_roll > oppenents_roll
        then player
        else Direction.reverse player
      in
      let dice = [ oppenents_roll; players_roll ] in
      make_pending_move game dice ~dir:starting_player)
  | Pending_roll direction ->
    let dice = Dice.roll () in
    make_pending_move game dice ~dir:direction
  | Pending_move _ ->
    failwith "Rolling twice is illegal: last roll must be played"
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
      | [] -> Pending_roll (Direction.reverse dir)
      | unplayed ->
        let options = Board.legal_moves board unplayed ~dir in
        Pending_move { direction = dir; dice = unplayed; options }
    in
    move.action, { board; state; move_log = move :: game.move_log }
  | _ -> failwith "Moves are only allowed after rolling the dice"
;;
