open Base

let tty_width () = Terminal.Size.get_columns () |> Option.value_exn
let tty_height () = Terminal.Size.get_rows () |> Option.value_exn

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

