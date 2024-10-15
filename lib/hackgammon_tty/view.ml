open Base
open Backgammon
open Theme

let repeat n x = List.init n ~f:(Fn.const x)

module Border = struct
  let tl = [ grey "┃"; grey "┣" ] @ repeat 12 (grey "┃")
  let tm = [ grey "┃"; grey "╇" ] @ repeat 12 (grey "┊")
  let tr = [ grey "┃"; grey "┫" ] @ repeat 12 (grey "┃")
  let bl = repeat 12 (grey "┃") @ [ grey "┣"; grey "┃" ]
  let bm = repeat 12 (grey "┊") @ [ grey "╈"; grey "┃" ]
  let br = repeat 12 (grey "┃") @ [ grey "┫"; grey "┃" ]

  let col_width = 6
  let quadrant_width = 35
  let inner_board_width = 2 * quadrant_width + col_width + 1

  let init_line n ~f = List.init n ~f |> String.concat

  let h_line corner_l mid corner_r =
    let inner = init_line inner_board_width ~f:(fun i ->
        if (i + 1) % col_width = 0 then grey mid else grey "━")
    in
    grey corner_l ^ inner ^ grey corner_r
  ;;

  let t = h_line "┏" "┳" "┓"
  let b = h_line "┗" "┻" "┛"

  let divider =
    let line =
      quadrant_width
      |> List.init ~f:(fun i ->
        if (i + 1) % col_width = 0 then grey "◈" else grey "┈")
      |> String.concat
    in
    grey "┠" ^ line ^ grey "┨" ^ "     " ^ grey "┠" ^ line ^ grey "┨"
  ;;
end

type quadrant_positions =
  { top_l : int list;
    top_r : int list;
    btm_l : int list;
    btm_r : int list
  }

(* TODO: Consider memoization *)
let quadrant_positions dir =
  let ( -- ) start stop =
    let stride = if start < stop then 1 else -1 in
    List.range start stop ~stop:`inclusive ~stride
  in
  match dir with
  | Direction.CW ->
    { top_l = 24 -- 19; top_r = 18 -- 13; btm_l = 1 -- 6; btm_r = 7 -- 12 }
  | CCW ->
    { top_l = 13 -- 18; top_r = 19 -- 24; btm_l = 12 -- 7; btm_r = 6 -- 1 }
;;

let empty_row = "     "
let h_bar = grey "━━━━━"
let clear_checker : _ format6 list = [ " ⡎⠉⡆ "; " ⠈⠉  " ]
let solid_checker : _ format6 list = [ " ⣴⣶⡄ "; " ⠙⠛⠁ " ]

let render_checker ~selected direction =
  let fmt = if selected then orange_fg else Fmt.str in
  match direction with
  | Direction.CW -> clear_checker |> List.map ~f:fmt
  | CCW -> solid_checker |> List.map ~f:fmt
;;

let render_checkers ?(selected = false) count level ~dir =
  let last_checker_idx =
    match level with
    | `top_l | `top_r -> count - 1
    | `btm_l | `btm_r -> 0
  in
  count
  |> List.init ~f:(fun i ->
    let selected = i = last_checker_idx && selected in
    render_checker dir ~selected)
  |> List.fold ~init:[] ~f:( @ )
;;

let render_checker_col ?(select_checker = false) count header quad_pos ~dir =
  let occupied_rows =
    render_checkers count quad_pos ~dir ~selected:select_checker
  in
  let fill_rows =
    12 - List.length occupied_rows |> List.init ~f:(Fn.const empty_row)
  in
  match quad_pos with
  | `top_l | `top_r -> header @ occupied_rows @ fill_rows
  | `btm_l | `btm_r -> fill_rows @ occupied_rows @ header
;;

let render_bar board quad_pos ~dir =
  let _ = board, dir in
  let count = board |> Board.bar |> Bar.get ~dir in
  let header = [ empty_row; empty_row ] in
  render_checker_col count header quad_pos ~dir
;;

let ( ^:: ) l1 l2 = List.map2_exn ~f:( ^ ) l1 l2
let concat_cols = List.reduce_exn ~f:( ^:: )

let render_checkers_alt ?(selected = false) ~level ~dir count =
  let last_checker_idx =
    match level with
    | `top -> count - 1
    | `btm -> 0
  in
  let with_checker i =
    let selected = selected && i = last_checker_idx in
    render_checker dir ~selected
  in
  count |> List.init ~f:with_checker |> List.fold ~init:[] ~f:( @ )
;;

let render_point_alt ?select_checker ?(select_pos = false) ~level point pos =
  let fmt = if select_pos then orange_bg else Fmt.str in
  let pos_str = fmt " %*d  " 2 pos in
  let render_checkers = render_checkers_alt ?selected:select_checker ~level in
  let occupied_rows =
    match point with
    | Point.Open -> []
    | Blot owner -> render_checkers 1 ~dir:owner
    | Closed { owner; count } -> render_checkers count ~dir:owner
  in
  let rem_rows = 12 - List.length occupied_rows in
  let fill_rows = rem_rows |> List.init ~f:(Fn.const empty_row) in
  match level with
  | `top -> pos_str :: h_bar :: occupied_rows @ fill_rows
  | `btm -> fill_rows @ occupied_rows @ [ h_bar ; pos_str ]
;;

let render_quadrant_alt ?src_select ?dest_select board dir positions level =
  let render_col i pos =
    let select_checker = src_select |> Option.exists ~f:(Int.equal pos) in
    let select_pos = dest_select |> Option.exists ~f:(Int.equal pos) in
    let point = Board.get board pos ~dir |> Or_error.ok_exn in
    let col = render_point_alt point pos ~level ~select_checker ~select_pos in
    assert (List.length col = 14);
    let border_m = match level with `top -> Border.tm | `btm -> Border.bm in
    if i = 0 then col else border_m ^:: col
  in
  positions |> List.mapi ~f:render_col |> concat_cols
;;

let render_board ?src_select ?dest_select board dir =
  let { top_l; top_r; btm_l; btm_r } = quadrant_positions dir in
  let render = render_quadrant_alt board dir ?src_select ?dest_select in
  let top_bar = render_bar board `top_l ~dir in
  let btm_bar = render_bar board `btm_l ~dir:(Direction.rev dir) in
  let quad_tl = render top_l `top in
  let quad_tr = render top_r `top in
  let quad_bl = render btm_l `btm in
  let quad_br = render btm_r `btm in
  let top_board =
    concat_cols
      [ Border.tl; quad_tl; Border.tr; top_bar; Border.tl; quad_tr; Border.tr ]
  in
  let btm_board =
    concat_cols
      [ Border.bl; quad_bl; Border.br; btm_bar; Border.bl; quad_br; Border.br ]
  in
  Border.t :: top_board @ [ Border.divider ] @ btm_board @ [ Border.b ]
;;

let render_menu game_state =
  let sep = "    |    " in
  let cat_item (curr_sep, acc) (key, desc) =
    let acc' = acc ^ curr_sep ^ bold key ^ " " ^ grey desc in
    sep, acc'
  in
  let make_menu items = items |> List.fold ~init:("", "") ~f:cat_item |> snd in
  let menu =
    match game_state with
    | Game.State.Pending_move _ ->
      make_menu
        [ "n", "next";
          "p", "prev";
          "<enter>", "select";
          "<esc>", "cancel";
          "u", "undo"
        ]
    | Pending_turn_completion _ ->
      make_menu [ "u", "undo"; "<enter>", "complete turn" ]
    | Pending_roll _ | Opening _ -> make_menu [ "r", "roll" ]
    | Completed _ -> bold "no menu yet"
  in
  [ menu ] |> Layout.(tty_width () |> center_h) |> List.hd_exn
;;
