open Base
open Backgammon
open Riot

type Message.t += Tty_resize of Terminal.Size.dimensions option

type model =
  { game : Game.t;
    perspective : Direction.t;
    movable_points : int list;
    legal_moves : (int, int list) List.Assoc.t;
    selection : int option
  }

let initial_model =
  { game = Game.init ();
    perspective = Direction.CCW;
    movable_points = [];
    legal_moves = [];
    selection = None
  }
;;

let init _model =
  let _ = Tty_resize (Terminal.Size.get_dimensions ()) in
  (* TODO: emit Tty_resize event *)
  (* Terminal.Size.set_changed_callback (fun () -> *)
  (*   ()); *)
  Minttea.Command.Seq [ Enter_alt_screen; Hide_cursor ]
;;

let handle_pending_game ({ game; perspective; _ } as model) event =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "r") ->
    let game = Game.roll game perspective in
    (match game with
     | Pending _ ->
       let model' =
         { model with game; perspective = Direction.reverse perspective }
       in
       model', Command.Noop
     | Active ({ direction; _ } as active_game) ->
       let legal_moves = Game.legal_moves active_game in
       let movable_points = legal_moves |> List.map ~f:(fun (k, _) -> k) in
       ( { game;
           movable_points;
           selection = List.hd movable_points;
           legal_moves;
           perspective = Direction.reverse direction
         },
         Command.Noop )
     | _ -> failwith "Illegal state change: Pending -> Completed")
  | _ -> model, Command.Noop
;;

(* HACK: This is too inefficient *)
let scroll_selection sel opts ~dir =
  opts
  |> List.findi ~f:(fun _ pos -> sel |> Option.exists ~f:(Int.equal pos))
  |> Option.bind ~f:(fun (i, _) ->
    match dir with
    | Direction.CW ->
      if i - 1 >= 0 then List.nth opts (i - 1) else List.last opts
    | CCW ->
      (match List.nth opts (i + 1) with
       | None -> List.hd opts
       | some -> some))
;;

let handle_active_game model event =
  let open Minttea in
  let { game; perspective; selection; movable_points; _ } = model in
  match event with
  | Event.KeyDown (Key "r") ->
    let game' = Game.roll game perspective in
    { model with game = game' }, Command.Noop
  | Event.KeyDown (Key "n") ->
    let selection =
      scroll_selection
        selection
        movable_points
        ~dir:(Direction.reverse perspective)
    in
    { model with selection }, Command.Noop
  | Event.KeyDown (Key "p") ->
    let selection =
      scroll_selection selection movable_points ~dir:perspective
    in
    { model with selection }, Command.Noop
  | _ -> model, Command.Noop
;;

(* TODO: This is only for debugging *)
let force_update model =
  { model with
    perspective = model.perspective |> Direction.reverse |> Direction.reverse
  }
;;

let toggle_perspective model =
  { model with perspective = Direction.reverse model.perspective }
;;

let update event model =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "q") -> model, Command.Quit
  | Event.KeyDown (Key "u") -> force_update model, Command.Noop
  | Event.KeyDown (Key "v") -> toggle_perspective model, Command.Noop
  | Event.Custom (Tty_resize _) -> failwith "TODO: handle TTY resize"
  | _ ->
    (match model.game with
     | Pending _ -> handle_pending_game model event
     | Active _ -> handle_active_game model event
     | Completed _ -> failwith "TODO: handle completed game")
;;

let view ({ game; selection; perspective; _ } as model) =
  let open Hackgammon_tty in
  let board = Game.curr_board game in
  let board_view = View.render_board board perspective ?selection in
  let tty_width = Layout.tty_width () in
  let join_lines = String.concat ~sep:"\n" in
  let centered_board = board_view |> Layout.center_h tty_width |> join_lines in
  let centered_banner =
    Banner.large |> Layout.center_h tty_width |> join_lines
  in
  let h_ruler = View.repeat tty_width "━" |> String.concat in
  let game_state =
    match game with
    | Pending _ -> "Pending"
    | Active _ -> "Active"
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
      model.selection
      (Fmt.Dump.list (Fmt.Dump.pair Fmt.int (Fmt.Dump.list Fmt.int)))
      model.legal_moves
  in
  [%string
    {|


%{centered_banner}


%{h_ruler}



%{centered_board}

%{game_info}
  |}]
;;

let app = Minttea.app ~init ~update ~view ()
let () = Minttea.start app ~initial_model
