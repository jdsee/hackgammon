open! Base
open Hkgm_std

type t =
  | Empty
  | Src of int Cyclic_list.t
  | Dest of
      { src : int;
        opts : int Cyclic_list.t
      }

let make = Cyclic_list.of_list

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
  | Empty -> assert false
  | Src opts -> Cyclic_list.value opts
  | Dest { opts; _ } -> Cyclic_list.value opts
;;
