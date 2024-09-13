open Backgammon.Game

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
  let view_direction = Direction.CCW in
  let board_view = render_board model.board view_direction in
  Fmt.str
    {|
Welcome to Hackgammon!
 ---
%s
Playing direction: %s %a
Current view: %s

|}
    board_view
    (match model.curr_player with
     | CW -> "CW"
     | CCW -> "CCW")
    Direction.pp
    model.curr_player
    (match view_direction with
     | CW -> "CW"
     | CCW -> "CCW")
;;

let app = Minttea.app ~init ~update ~view ()
let () = Minttea.start app ~initial_model
