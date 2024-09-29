open Base
open Hkgm_std

type t =
  | Empty
  | Src of (int * int list) Cyclic_list.t
  | Dest of
      { src : int;
        opts : int Cyclic_list.t
      }

let make move_options =
  let options_by_src =
    List.Assoc.sort_and_group move_options ~compare:Int.compare
  in
  match options_by_src with
  | [] -> Empty
  | [ (src, dests) ] -> Dest { src; opts = Cyclic_list.of_list dests }
  | move_options -> Src (Cyclic_list.of_list move_options)
;;

let next = function
  | Empty -> assert false
  | Src opts -> Src (Cyclic_list.next opts)
  | Dest { src; opts } -> Dest { src; opts = Cyclic_list.next opts }
;;

let prev = function
  | Empty -> assert false
  | Src opts -> Src (Cyclic_list.prev opts)
  | Dest { src; opts } -> Dest { src; opts = Cyclic_list.prev opts }
;;

let value = function
  | Empty -> None
  | Src opts -> opts |> Cyclic_list.value |> Option.map ~f:(fun (src, _) -> src)
  | Dest { opts; _ } -> Cyclic_list.value opts
;;

let confirm = function
  | Empty -> failwith "Cannot confirm Empty selection"
  | Src src_opts ->
    let src, dest_opts = Cyclic_list.value src_opts |> Option.value_exn in
    (match dest_opts with
     | [ dest ] -> `Choice (src, dest)
     | _ ->
       let opts = Cyclic_list.of_list dest_opts in
       let selection = Dest { src; opts } in
       `Sub_select selection)
  | Dest { src; opts } ->
    let dest = opts |> Cyclic_list.value |> Option.value_exn in
    `Choice (src, dest)
;;
