open Base

module Single
  (* : sig *)
  (*   type t [@@deriving show, equal] *)
  (*   val roll : unit -> t *)
  (*   val to_int : t -> int *)
  (*   val ( == ) : t -> t -> bool *)
  (* end *) =
struct
  type t = int [@@deriving show, equal]

  let roll () = Random.int 6 + 1
  let to_int die = die
  let ( == ) = ( = )
end

type single = int [@@deriving show, equal]
type t = Single.t list [@@deriving show, equal]

let roll_single () = Single.roll ()

let roll () =
  let fst = roll_single () in
  let snd = roll_single () in
  if Single.equal fst snd then [ fst; fst; fst; fst ] else [ fst; snd ]
;;

let update dice played =
  let rec loop ?(acc = []) = function
    | [] -> acc
    | hd :: tl when hd = played -> List.rev acc @ tl
    | hd :: tl -> loop ~acc:(hd :: acc) tl
  in
  loop dice
;;

let to_ints = List.map ~f:Single.to_int
