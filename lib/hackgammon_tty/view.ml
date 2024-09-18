open Base
open Backgammon

let repeat n x = List.init n ~f:(Fn.const x)
let border_tl = [ "┏"; "┃"; "┣" ] @ repeat 12 "┃"
let border_tm = [ "┳"; "┃"; "╇" ] @ repeat 12 "┊"
let border_tr = [ "┓"; "┃"; "┫" ] @ repeat 12 "┃"
let border_bl = repeat 12 "┃" @ [ "┣"; "┃"; "┗" ]
let border_bm = repeat 12 "┊" @ [ "╈"; "┃"; "┻" ]
let border_br = repeat 12 "┃" @ [ "┫"; "┃"; "┛" ]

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
let h_bar = "━━━━━"
let clear_checker : _ format6 list = [ " ⡎⠉⡆ "; " ⠈⠉  " ]
let solid_checker : _ format6 list = [ " ⣴⣶⡄ "; " ⠙⠛⠁ " ]

let orange_fg fmt =
  let orange = Spices.color "#FF8800" in
  Spices.(fg orange default |> build) fmt
;;

let render_checker ~selected direction =
  let fmt = if selected then orange_fg else Fmt.str in
  match direction with
  | Direction.CW -> clear_checker |> List.map ~f:fmt
  | CCW -> solid_checker |> List.map ~f:fmt
;;

let render_point ?(selected = false) (point : Point.t) pos level =
  let pos_str = Fmt.str " %*d  " 2 pos in
  let header = [ h_bar; pos_str; h_bar ] in
  let empty_rows = List.init ~f:(Fn.const empty_row) in
  let occupied_rows =
    match point with
    | Open -> []
    | Blot owner -> render_checker owner ~selected
    | Closed { owner; count } ->
      let last_checker_i =
        match level with
        | `Top -> count - 1
        | `Bottom -> 0
      in
      count
      |> List.init ~f:(fun i ->
        let selected = i = last_checker_i && selected in
        render_checker owner ~selected)
      |> List.fold ~init:[] ~f:( @ )
  in
  let fill_rows = 12 - List.length occupied_rows |> empty_rows in
  match level with
  | `Top -> header @ occupied_rows @ fill_rows
  | `Bottom -> fill_rows @ occupied_rows @ header
;;

let ( ^:: ) l1 l2 = List.map2_exn ~f:( ^ ) l1 l2
let concat_cols = List.reduce_exn ~f:( ^:: )

let render_quadrant ?selection board dir positions level =
  let len = List.length positions in
  let border_l, border_m, border_r =
    match level with
    | `Top -> border_tl, border_tm, border_tr
    | `Bottom -> border_bl, border_bm, border_br
  in
  let render_col i pos =
    let selected = selection |> Option.exists ~f:(Int.equal pos) in
    let point = Board.get board pos ~dir |> Or_error.ok_exn in
    let col = render_point point pos level ~selected in
    if i = 0
    then border_l ^:: col
    else if i = len - 1
    then border_m ^:: col ^:: border_r
    else border_m ^:: col
  in
  positions |> List.mapi ~f:render_col |> concat_cols
;;

let render_board ?selection board dir =
  let { top_l; top_r; btm_l; btm_r } = quadrant_positions dir in
  let render = render_quadrant board dir ?selection in
  let top_half = render top_l `Top ^:: render top_r `Top in
  let btm_half = render btm_l `Bottom ^:: render btm_r `Bottom in
  let col_width = 6 in
  let quadrant_width = 35 in
  let line =
    quadrant_width
    |> List.init ~f:(fun i -> if (i + 1) % col_width = 0 then "◈" else "┈")
    |> String.concat
  in
  let divider = "┠" ^ line ^ "╂╂" ^ line ^ "┨" in
  top_half @ [ divider ] @ btm_half
;;
