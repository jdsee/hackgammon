open Base

type t = int * int

let roll_one () = Random.int 6 + 1
let roll_two () = roll_one (), roll_one ()
