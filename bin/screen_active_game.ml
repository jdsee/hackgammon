open Base
open Backgammon
open Hkgm_std

type model =
  { game : Game.t;
    perspective : Direction.t;
    legal_moves : (int, int list) List.Assoc.t;
    selection : Select.t
  }

let initial_model =
  { game = Game.init ();
    perspective = Direction.CCW;
    legal_moves = [];
    selection = Select.Empty
  }
;;

let toggle_perspective model =
  { model with perspective = Direction.reverse model.perspective }
;;

let handle_opening event ({ game; perspective; _ } as model) =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "r") ->
    let game = Game.roll game perspective in
    (match game.state with
     | Opening _ ->
       let perspective = Direction.reverse perspective in
       { model with game; perspective }, Command.Noop
     | Pending_roll direction | Pending_move { direction; _ } ->
       let legal_moves = Game.legal_moves game in
       let src_select =
         legal_moves |> List.map ~f:(fun (k, _) -> k) |> Select.make
       in
       ( { game;
           selection = Select.Src src_select;
           legal_moves;
           perspective = direction
         },
         Command.Noop )
     | _ -> failwith "Illegal state change: Opening -> Completed")
  | _ -> model, Command.Noop
;;

let handle_pending_roll event ({ game; perspective; _ } as model) =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "r") ->
    let game' = Game.roll game perspective in
    { model with game = game' }, Command.Noop
  | _ -> model, Command.Noop
;;

let confirm_selection ({ game; selection; legal_moves; _ } as model) =
  match selection with
  | Select.Empty -> failwith "No src selected in pending_move state"
  | Src src_opts ->
    let src = Cyclic_list.value src_opts |> Option.value_exn in
    let dest_opts =
      List.Assoc.find legal_moves src ~equal:Int.equal
      |> Option.map ~f:Cyclic_list.of_list
      |> Option.value_exn
    in
    let selection = Select.Dest { src; opts = dest_opts } in
    { model with selection }
  | Dest { src; opts } ->
    let dest = opts |> Cyclic_list.value |> Option.value_exn in
    let _action, game = Game.move game ~src ~dest |> Or_error.ok_exn in
    (match game.state with
     | Pending_move _ ->
       let legal_moves = Game.legal_moves game in
       let src_opts =
         legal_moves |> List.map ~f:(fun (k, _) -> k) |> Select.make
       in
       { model with game; selection = Select.Src src_opts }
     | _ -> { model with game; selection = Empty })
;;

let handle_pending_move event model =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "n") ->
    let selection = Select.next model.selection in
    { model with selection }, Command.Noop
  | Event.KeyDown (Key "p") ->
    let selection = Select.prev model.selection in
    { model with selection }, Command.Noop
  | Event.KeyDown Space ->
    let model = confirm_selection model in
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
     | Completed _ -> failwith "TODO: handle completed game")
;;

let view ({ game; perspective; selection; _ } as model) =
  let open Hkgm_tty in
  let board = game.board in
  let src_select, dest_select =
    match selection with
    | Empty -> None, None
    | Src opts -> Cyclic_list.value opts, None
    | Dest { src; opts } -> Some src, Cyclic_list.value opts
  in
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
    | Completed _ -> "Completed"
  in
  let game_info =
    Fmt.str
      {|
Game: %s
Current dice: %a
Perspective: %a
Current direction: %a
Selected point: %a
Legal moves: %a
|}
      game_state
      (Fmt.Dump.pair (Fmt.Dump.option Fmt.int) (Fmt.Dump.option Fmt.int))
      (Game.curr_dice game)
      Direction.pp
      perspective
      (Fmt.Dump.option Direction.pp)
      (Game.curr_direction game)
      (Fmt.Dump.option Fmt.int)
      src_select
      (Fmt.Dump.list (Fmt.Dump.pair Fmt.int (Fmt.Dump.list Fmt.int)))
      model.legal_moves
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
