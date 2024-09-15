open Base

type t =
  | Open
  | Blot of Direction.t
  | Closed of
      { owner : Direction.t;
        count : int
      }
[@@deriving equal]

let pp fmt = function
  | Open -> Fmt.pf fmt "   "
  | Blot dir -> Fmt.pf fmt "-%a-" Direction.pp dir
  | Closed { owner; count } -> Fmt.pf fmt "%a:%d" Direction.pp owner count
;;

let owner_of = function
  | Open -> None
  | Blot owner | Closed { owner; _ } -> Some owner
;;
