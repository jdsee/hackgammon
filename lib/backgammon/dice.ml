open Base

(* type t = int * int [@@deriving show, equal] *)

type t =
  | Unplayed of int * int
  | Partially_played of
      { unplayed : int;
        played : int
      }
[@@deriving show, equal]

type single = int [@@deriving show, equal]

let unplayed = function
  | Unplayed (d1, d2) -> [ d1; d2 ]
  | Partially_played { unplayed; _ } -> [ unplayed ]
;;

let roll_one () = Random.int 6 + 1
let roll () = Unplayed (roll_one (), roll_one ())
