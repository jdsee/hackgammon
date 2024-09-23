open Base

type 'a elem =
  { value : 'a;
    mutable next : 'a elem option;
    mutable prev : 'a elem option
  }
[@@deriving show]

type 'a t = 'a elem option [@@deriving show]

let of_list alist =
  let rec aux ?prev ?first xs =
    match xs, prev, first with
    | value :: [], None, None -> Some { value; prev = None; next = None }
    | value :: tl, None, None ->
      let first = Some { value; prev = None; next = None } in
      aux tl ?prev:first ?first
    | value :: [], Some prev_e, Some first_e ->
      let last_e = { value; prev; next = None } in
      let last = Some last_e in
      prev_e.next <- last;
      first_e.prev <- last;
      last_e.next <- first;
      first
    | value :: tl, Some prev_e, first ->
      let next = Some { value; prev; next = None } in
      prev_e.next <- next;
      aux tl ?prev:next ?first
    | _ -> None
  in
  aux alist
;;

let next = Option.map ~f:(fun x -> x.next)
let prev = Option.map ~f:(fun x -> x.prev)
