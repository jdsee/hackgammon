open Base
open Backgammon
open Hkgm_std
open Let_syntax.Option

type t =
  | Empty
  | Src of (int * Dice.t) Cyclic_list.t
  | Dest of
      { src : int;
        dice : Dice.Single.t Cyclic_list.t
      }

let make move_options =
  let options_by_src =
    List.Assoc.sort_and_group move_options ~compare:Int.compare
  in
  match options_by_src with
  | [] -> Empty
  | [ (src, dests) ] -> Dest { src; dice = Cyclic_list.of_list dests }
  | move_options -> Src (Cyclic_list.of_list move_options)
;;

let next = function
  | Empty -> assert false
  | Src opts -> Src (Cyclic_list.next opts)
  | Dest { src; dice } -> Dest { src; dice = Cyclic_list.next dice }
;;

let prev = function
  | Empty -> assert false
  | Src opts -> Src (Cyclic_list.prev opts)
  | Dest { src; dice } -> Dest { src; dice = Cyclic_list.prev dice }
;;

let curr_pos = function
  | Empty -> None
  | Src opts -> opts |> Cyclic_list.value |> Option.map ~f:(fun (src, _) -> src)
  | Dest { src; dice } ->
    let+ roll = Cyclic_list.value dice in
    (match src with
     | 0 -> Bar.re_entry_pos_of roll
     | _ -> src - roll)
;;

let confirm = function
  | Empty -> failwith "Cannot confirm Empty selection"
  | Src src_opts ->
    let src, dice = Cyclic_list.value src_opts |> Option.value_exn in
    (match dice with
     | [ roll ] -> `Choice (src, roll)
     | _ ->
       let dice = Cyclic_list.of_list dice in
       let selection = Dest { src; dice } in
       `Sub_select selection)
  | Dest { src; dice } ->
    let roll = dice |> Cyclic_list.value |> Option.value_exn in
    `Choice (src, roll)
;;
