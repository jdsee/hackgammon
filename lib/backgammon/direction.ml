type t =
  | CW
  | CCW
[@@deriving equal]

let pp fmt = function
  | CW -> Fmt.pf fmt "◯"
  | CCW -> Fmt.pf fmt "●"
;;

let ( == ) = equal

let reverse = function
  | CW -> CCW
  | CCW -> CW
;;
