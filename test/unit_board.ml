open Base
open Backgammon

let board_testable = Alcotest.testable Board.pp Board.equal
let point_testable = Alcotest.testable Point.pp Point.equal
let move_testable = Alcotest.testable Move.pp Move.equal
let move_action_testable = Alcotest.testable Move.Action.pp Move.Action.equal

let test_board_point_open_on_init pos ~dir () =
  let init_board = Board.init () in
  Alcotest.check
    point_testable
    (Fmt.str "Should return open point #%d on initial board" pos)
    Point.Open
    (Board.get init_board pos ~dir |> Or_error.ok_exn)
;;

let test_blot_in_ace_point_can_be_hit () =
  let active_dir, opponent_dir = Direction.CCW, Direction.CW in
  let _, board =
    Board.init ()
    |> Board.move ~src:24 ~roll:3 ~dir:opponent_dir
    |> Or_error.ok_exn
  in
  let last_move, _ =
    Board.move board ~src:6 ~roll:5 ~dir:active_dir |> Or_error.ok_exn
  in
  Alcotest.check
    move_action_testable
    (Fmt.str "Should be able to hit opponents (CW) blot on point 1")
    Hit
    last_move.action
;;

(* TODO: This could be a good candidate for a property-based test*)
let test_undo_moves_on_initial_board () =
  let active_dir = Direction.CCW in
  let init_board = Board.init () in
  (* TODO: Would it make more sense to keep the move_log on the board? *)
  let move, board =
    init_board |> Board.move ~src:24 ~roll:4 ~dir:active_dir |> Or_error.ok_exn
  in
  let resetted_board = Board.undo_move board move in
  Alcotest.check
    board_testable
    (Fmt.str "Should return to exact previous board state when undoing a move")
    init_board
    resetted_board
;;

(* TODO:
   Test Scenarios:
   - Turns are switched, when not all or no dices can by played
   - Undo is only possible for plays of current turn
   - Simple Bear-off is possible
*)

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
        test_blot_in_ace_point_can_be_hit;
      test_case
        (Fmt.str "Undo move on initial board")
        `Quick
        test_undo_moves_on_initial_board
    ]
;;
