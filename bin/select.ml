open! Base
open Backgammon
open Hkgm_std

type t =
  | Empty
  | Src of Game.move_options Cyclic_list.t
  | Dest of
      { src : int;
        opts : int Cyclic_list.t
      }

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
