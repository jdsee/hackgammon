open Base

let banner_lg =
  [ "██╗  ██╗ █████╗  ██████╗██╗  ██╗ ██████╗  █████╗ ███╗   ███╗███╗   ███╗ ██████╗ ███╗   ██╗";
    "██║  ██║██╔══██╗██╔════╝██║ ██╔╝██╔════╝ ██╔══██╗████╗ ████║████╗ ████║██╔═══██╗████╗  ██║";
    "███████║███████║██║     █████╔╝ ██║  ███╗███████║██╔████╔██║██╔████╔██║██║   ██║██╔██╗ ██║";
    "██╔══██║██╔══██║██║     ██╔═██╗ ██║   ██║██╔══██║██║╚██╔╝██║██║╚██╔╝██║██║   ██║██║╚██╗██║";
    "██║  ██║██║  ██║╚██████╗██║  ██╗╚██████╔╝██║  ██║██║ ╚═╝ ██║██║ ╚═╝ ██║╚██████╔╝██║ ╚████║";
    "╚═╝  ╚═╝╚═╝  ╚═╝ ╚═════╝╚═╝  ╚═╝ ╚═════╝ ╚═╝  ╚═╝╚═╝     ╚═╝╚═╝     ╚═╝ ╚═════╝ ╚═╝  ╚═══╝"
  ]
;;

module Tty_util = struct
  let tty_width () = Terminal.Size.get_columns () |> Option.value_exn

  (* TODO: Handle smaller tty sizes *)
  let center_h tty_width rows =
    let make_padding s =
      let elem_width = Terminal.guess_printed_width s in
      (tty_width - elem_width) / 2 |> String.init ~f:(Fn.const ' ')
    in
    let board_padding = rows |> List.hd_exn |> make_padding in
    rows |> List.map ~f:(fun row -> board_padding ^ row)
  ;;

  let center_v s =
    let tty_height = Terminal.Size.get_rows () |> Option.value_exn in
    let elem_height = String.count s ~f:(Char.equal '\n') in
    let top_padding =
      (tty_height - elem_height) / 2 |> String.init ~f:(Fn.const '\n')
    in
    top_padding ^ s
  ;;
end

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
let quadrant_positions direction =
  let ( -- ) start stop =
    let stride = if start < stop then 1 else -1 in
    List.range start stop ~stop:`inclusive ~stride
  in
  match direction with
  | Direction.CW ->
    { top_l = 24 -- 19; top_r = 18 -- 13; btm_l = 1 -- 6; btm_r = 7 -- 12 }
  | CCW ->
    { top_l = 13 -- 18; top_r = 19 -- 24; btm_l = 12 -- 7; btm_r = 6 -- 1 }
;;

let empty_row = "     "
let h_bar = "━━━━━"
let clear_checker = [ " ⡎⠉⡆ "; " ⠈⠉  " ]
let solid_checker = [ " ⣴⣶⡄ "; " ⠙⠛⠁ " ]

let render_checker = function
  | Direction.CW -> clear_checker
  | CCW -> solid_checker
;;

let render_point (point : Point.t) pos level =
  let pos_str = Fmt.str " %*d  " 2 pos in
  let header = [ h_bar; pos_str; h_bar ] in
  let empty_rows = List.init ~f:(Fn.const empty_row) in
  let occupied_rows =
    match point with
    | Open -> []
    | Blot owner -> render_checker owner
    | Closed { owner; count } ->
      count
      |> List.init ~f:(fun _ -> render_checker owner)
      |> List.fold ~init:[] ~f:( @ )
  in
  let fill_rows = 12 - List.length occupied_rows |> empty_rows in
  match level with
  | `Top -> header @ occupied_rows @ fill_rows
  | `Bottom -> fill_rows @ occupied_rows @ header
;;

let ( ^:: ) l1 l2 = List.map2_exn ~f:( ^ ) l1 l2
let concat_cols = List.reduce_exn ~f:( ^:: )

let render_quadrant board direction positions level =
  let len = List.length positions in
  let border_l, border_m, border_r =
    match level with
    | `Top -> border_tl, border_tm, border_tr
    | `Bottom -> border_bl, border_bm, border_br
  in
  let render_col i pos =
    let point = Board.point board pos direction in
    let col = render_point point pos level in
    if i = 0
    then border_l ^:: col
    else if i = len - 1
    then border_m ^:: col ^:: border_r
    else border_m ^:: col
  in
  positions |> List.mapi ~f:render_col |> concat_cols
;;

let render_board board direction =
  let { top_l; top_r; btm_l; btm_r } = quadrant_positions direction in
  let render = render_quadrant board direction in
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
