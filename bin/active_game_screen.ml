open Base
open Backgammon

type model =
  { game : Game.t;
    perspective : Direction.t;
    selection : Select.t
  }

let initial_model =
  { game = Game.init (); perspective = Direction.CCW; selection = Select.Empty }
;;

let toggle_perspective model =
  { model with perspective = Direction.rev model.perspective }
;;

let handle_opening event ({ game; perspective; _ } as model) =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "r") ->
    let game = Game.roll game ~dir:perspective in
    (match game.state with
     | Opening _ ->
       let perspective = Direction.rev perspective in
       { model with game; perspective }, Command.Noop
     | Pending_roll direction ->
       let selection = Select.Empty in
       { game; selection; perspective = direction }, Command.Noop
     | Pending_move { direction; move_options; _ } ->
       let selection = Select.make move_options in
       { game; selection; perspective = direction }, Command.Noop
     | _ -> failwith "Unexpeted game state after opening")
  | _ -> model, Command.Noop
;;

let handle_pending_roll event ({ game; perspective; _ } as model) =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "r") ->
    let game = Game.roll game ~dir:perspective in
    (match game.state with
     | Pending_move { direction; move_options; _ } ->
       let selection = Select.make move_options in
       { game; selection; perspective = direction }, Command.Noop
     | Pending_turn_completion direction ->
       { game; selection = Empty; perspective = direction }, Command.Noop
     | Pending_roll _ ->
       failwith "Illegal state change: Pending_roll -> Pending_roll"
     | Opening _ -> failwith "Illegal state change: Pending_roll -> Opening"
     | Completed _ -> failwith "Illegal state change: Pending_roll -> Completed")
  | _ -> model, Command.Noop
;;

let confirm_selection ({ game; selection; _ } as model) =
  match Select.confirm selection with
  | `Choice (src, roll) ->
    let action, game = Game.move game ~src ~roll |> Or_error.ok_exn in
    Logs.debug (fun m -> m "Completed move: %a" Move.Action.pp action);
    (match game.state with
     | Pending_move { move_options; _ } ->
       let prev_dest = src - roll in
       let selection = Select.make move_options ~prev_dest in
       { model with game; selection }
     | Pending_turn_completion _ -> { model with game; selection = Empty }
     | Pending_roll _ -> { model with game; selection = Empty }
     | _ -> failwith "Illegal state: selection confirmation failed")
  | `Sub_select selection -> { model with selection }
;;

let undo_last_move model =
  let game =
    match Game.undo model.game with
    | Ok game -> game
    | Error err ->
      Logs.warn (fun m ->
        err |> Error.to_string_mach |> m "Undo attempt failed: %s");
      model.game
  in
  let move_options = Game.curr_move_options game in
  let selection = Select.make move_options in
  { model with game; selection }
;;

let handle_pending_move event model =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "k") ->
    let selection = Select.next model.selection in
    { model with selection }, Command.Noop
  | Event.KeyDown (Key "j") ->
    let selection = Select.prev model.selection in
    { model with selection }, Command.Noop
  | Event.KeyDown (Key "u") ->
    let model = undo_last_move model in
    model, Command.Noop
  | Event.KeyDown Escape ->
    let selection = Select.cancel model.selection in
    { model with selection }, Command.Noop
  | Event.KeyDown Enter ->
    let model = confirm_selection model in
    model, Command.Noop
  | _ -> model, Command.Noop
;;

let handle_pending_confirmation event model =
  let open Minttea in
  match event with
  | Event.KeyDown Enter ->
    Logs.debug (fun m -> m "Completing turn");
    let game = Game.complete_turn model.game in
    let perspective = Direction.rev model.perspective in
    { model with game; perspective }, Command.Noop
  | Event.KeyDown (Key "u") ->
    let model = undo_last_move model in
    model, Command.Noop
  | _ -> model, Command.Noop
;;

let update event model =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "v") -> toggle_perspective model, Command.Noop
  | _ ->
    (match model.game.state with
     | Opening _ -> handle_opening event model
     | Pending_roll _ -> handle_pending_roll event model
     | Pending_move _ -> handle_pending_move event model
     | Pending_turn_completion _ -> handle_pending_confirmation event model
     | Completed _ -> failwith "TODO: handle completed game")
;;

let view { game; perspective; selection; _ } =
  let open Hkgm_tty in
  let board = game.board in
  let src_select, dest_select = Select.curr_pos selection in
  let board_view =
    View.render_board board perspective ?src_select ?dest_select
  in
  let tty_width = Layout.tty_width () in
  let join_lines = String.concat ~sep:"\n" in
  let centered_board = board_view |> Layout.center_h tty_width |> join_lines in
  let centered_banner =
    Banner.large |> Layout.center_h tty_width |> join_lines
  in
  let h_ruler = View.repeat tty_width (Theme.grey "━") |> String.concat in
  (* TODO: move menu rendering to hkgm_tty *)
  let menu = View.render_menu game.state in
  let game_state =
    match game.state with
    | Opening _ -> "Opening"
    | Pending_move _ -> "Pending_move"
    | Pending_roll _ -> "Pending_roll"
    | Pending_turn_completion _ -> "Pending_turn_completion"
    | Completed _ -> "Completed"
  in
  let move_options =
    match game.state with
    | Pending_move { move_options; _ } -> move_options
    | _ -> []
  in
  let game_info =
    Fmt.str
      {|
Game: %s
Current dice: %a
Perspective: %a
Current direction: %a
Selected point: %a
Bar: %a
Move Options: %a
|}
      game_state
      Dice.pp
      (Game.curr_dice game)
      Direction.pp
      perspective
      (Fmt.Dump.option Direction.pp)
      (Game.curr_direction game)
      (Fmt.Dump.pair (Fmt.Dump.option Fmt.int) (Fmt.Dump.option Fmt.int))
      (src_select, dest_select)
      Bar.pp
      (Board.bar board)
      (Fmt.Dump.list (Fmt.Dump.pair Fmt.int Fmt.int))
      move_options
  in
  [%string
    {|


%{centered_banner}


%{h_ruler}



%{centered_board}
%{menu}

%{game_info}
  |}]
;;
