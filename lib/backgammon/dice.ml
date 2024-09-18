open Base

type t = int * int [@@deriving show]
type single = int [@@deriving show]
type double = int * int [@@deriving show]

let roll_one () = Random.int 6 + 1
let roll_two () = roll_one (), roll_one ()
