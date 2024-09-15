open Base
open Backgammon

type model =
  { game : Game.t;
    players_direction : Direction.t
  }

let initial_model = { game = Game.init (); players_direction = CCW }
let init _model = Minttea.Command.Enter_alt_screen

let handle_pending_game model event =
  let open Minttea in
  match event with
  | Event.KeyDown (Key "r") ->
    let game' = Game.roll model.game model.players_direction in
    game', Command.Quit
  | _ -> model, Command.Noop
;;

let update event model =
  let open Minttea in
  let { game; _ } = model in
  match event with
  | Event.KeyDown (Key "q") -> model, Command.Quit
  | _ ->
    (match game with
     | Pending -> handle_pending_game model event
     | Active _ -> failwith "TODO"
     | Completed _ -> failwith "TODO")
;;

let view model =
  let open Hackgammon_tty in
  let board = Game.curr_board model.game in
  let view_direction = Direction.CW in
  let board_view = View.render_board board view_direction in
  let tty_width = Layout.tty_width () in
  let join_lines = String.concat ~sep:"\n" in
  let centered_board = board_view |> Layout.center_h tty_width |> join_lines in
  let centered_banner =
    Banner.large |> Layout.center_h tty_width |> join_lines
  in
  let h_ruler = View.repeat tty_width "━" |> String.concat in
  [%string {|


%{centered_banner}


%{h_ruler}



%{centered_board}
  |}]
;;

let app = Minttea.app ~init ~update ~view ()
let () = Minttea.start app ~initial_model
