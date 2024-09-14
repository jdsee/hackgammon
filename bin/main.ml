open Base
open Backgammon

type model =
  { board : Board.t;
    curr_player : Direction.t
  }

let initial_model = { board = Board.init (); curr_player = CCW }
let init _model = Minttea.Command.Enter_alt_screen

let update event model =
  let open Minttea in
  let { board; curr_player; _ } = model in
  match event with
  | Event.KeyDown (Key "q") -> model, Command.Quit
  | Event.KeyDown (Key "x") ->
    let target_point = 2 in
    (match Board.point board target_point curr_player with
     | Point.Open ->
       let board =
         Board.set board target_point curr_player (Blot curr_player)
       in
       { model with board }, Command.Noop
     | Point.Blot owner ->
       let updated_board =
         Board.set board target_point curr_player (Closed { owner; count = 2 })
       in
       { model with board = updated_board }, Command.Noop
     | Point.Closed { owner; count } ->
       let board =
         Board.set
           board
           target_point
           curr_player
           (Closed { owner; count = count + 1 })
       in
       { model with board }, Command.Noop)
  | _ -> model, Command.Noop
;;

let view model =
  let open Tui_view in
  let open Tui_view.Tty_util in
  let view_direction = Direction.CW in
  let board_view = render_board model.board view_direction in
  let tty_width = tty_width () in
  let join_lines = String.concat ~sep:"\n" in
  let centered_board = board_view |> center_h tty_width |> join_lines in
  let centered_banner = banner_lg |> center_h tty_width |> join_lines in
  let h_ruler = Tui_view.repeat tty_width "━" |> String.concat in
  let viewport =
    [%string {|


%{centered_banner}


%{h_ruler}

%{centered_board}
  |}]
  in
  viewport
;;

let app = Minttea.app ~init ~update ~view ()
let () = Minttea.start app ~initial_model
