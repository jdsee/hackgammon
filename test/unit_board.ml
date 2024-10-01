open Base
open Backgammon

let point = Alcotest.testable Point.pp Point.equal
let move = Alcotest.testable Move.pp Move.equal
let move_action = Alcotest.testable Move.Action.pp Move.Action.equal

let test_board_point_open_on_init pos ~dir () =
  let init_board = Board.init () in
  Alcotest.check
    point
    (Fmt.str "Should return open point #%d on initial board" pos)
    Point.Open
    (Board.get init_board pos ~dir |> Or_error.ok_exn)
;;

let test_blot_in_ace_point_can_be_hit () =
  let active_player = Direction.CCW
  and opponent = Direction.CW in
  let _, board =
    Board.init () |> Board.move ~src:24 ~roll:3 ~dir:opponent |> Or_error.ok_exn
  in
  let last_move, _ =
    Board.move board ~src:6 ~roll:5 ~dir:active_player |> Or_error.ok_exn
  in
  Alcotest.check
    move_action
    (Fmt.str "Should be able to hit opponents (CW) blot on point 1")
    Hit
    last_move.action
;;

let tests =
  let open Alcotest in
  let valid_point_positions = List.range 2 5 ~stop:`inclusive in
  let test_data =
    List.cartesian_product valid_point_positions [ Direction.CW; CCW ]
  in
  List.map test_data ~f:(fun (pos, dir) ->
    test_case
      (Fmt.str "Point #%d in direction '%a'" pos Direction.pp dir)
      `Quick
      (test_board_point_open_on_init pos ~dir))
  @ [ test_case
        (Fmt.str "Hit opponents Blot in Ace-Point")
        `Quick
        test_blot_in_ace_point_can_be_hit
    ]
;;
