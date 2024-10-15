open Base
open Backgammon
open Hkgm_std
open Option.Monad_infix

type src_select = (int * Dice.t) Cyclic_list.t

(* TODO:
   Consider reducing the Select type down to single structure with src and dice options.
   It''s probably simpler since we have to keep these options around for cancellation. *)
type t =
  | Empty
  | Src of src_select
  | Dest of
      { src_opts : src_select;
        dice : Dice.Single.t Cyclic_list.t
      }

let make ?prev_dest move_options =
  let options_by_src =
    List.Assoc.sort_and_group move_options ~compare:Int.compare
  in
  match options_by_src with
  | [] -> Empty
  | [ (src, dice) ] ->
    let src_opts = Cyclic_list.of_list [ src, dice ] in
    Dest { src_opts; dice = Cyclic_list.of_list dice }
  | move_options ->
    let src_select = Cyclic_list.of_list move_options in
    let len = List.length move_options in
    (* TODO: This should be part of Cyclic_list module *)
    let rec preselect cl n =
      match n, Cyclic_list.value cl with
      | 0, _ | _, None ->
        Logs.debug (fun m -> m "Moving on without pre-selection");
        src_select
      | _, Some (src, _) when Option.exists ~f:(Int.equal src) prev_dest ->
        Logs.debug (fun m -> m "Pre-selected src %d" src);
        cl
      | _, Some _ -> preselect (Cyclic_list.next cl) (n - 1)
    in
    let src_select = preselect src_select len in
    Src src_select
;;

let next = function
  | Empty -> Empty
  | Src opts -> Src (Cyclic_list.next opts)
  | Dest { src_opts; dice } -> Dest { src_opts; dice = Cyclic_list.next dice }
;;

let prev = function
  | Empty -> Empty
  | Src opts -> Src (Cyclic_list.prev opts)
  | Dest { src_opts; dice } -> Dest { src_opts; dice = Cyclic_list.prev dice }
;;

let curr_pos = function
  | Empty -> None, None
  | Src opts ->
    let src = opts |> Cyclic_list.value >>| fun (src, _) -> src in
    src, None
  | Dest { src_opts; dice } ->
    let src, _ = src_opts |> Cyclic_list.value |> Option.value_exn in
    let to_dest roll =
      match src with
      | 0 -> Bar.re_entry_pos_of roll
      | _ -> src - roll
    in
    let dest = Cyclic_list.value dice >>| to_dest in
    Some src, dest
;;

let confirm = function
  | Empty -> failwith "Cannot confirm Empty selection"
  | Src src_opts ->
    let src, dice = Cyclic_list.value src_opts |> Option.value_exn in
    (match dice with
     | [ roll ] -> `Choice (src, roll)
     | _ ->
       let dice = Cyclic_list.of_list dice in
       let selection = Dest { src_opts; dice } in
       `Sub_select selection)
  | Dest { src_opts; dice } ->
    let src, _ = Cyclic_list.value src_opts |> Option.value_exn in
    let roll = dice |> Cyclic_list.value |> Option.value_exn in
    `Choice (src, roll)
;;

let cancel = function
  | Empty -> Empty
  | Src _ as src -> src
  | Dest { src_opts; _ } -> Src src_opts
;;
