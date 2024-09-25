type 'a elem =
  { value : 'a;
    mutable next : 'a elem option;
    mutable prev : 'a elem option
  }
[@@deriving show]

type 'a t = 'a elem option [@@deriving show]

let of_list xs =
  let rec aux ?prev ?first xs =
    match xs, prev, first with
    | value :: [], None, None ->
      let singleton = { value; prev = None; next = None } in
      singleton.prev <- Some singleton;
      singleton.next <- Some singleton;
      Some singleton
    | value :: tl, None, None ->
      let first = Some { value; prev = None; next = None } in
      aux tl ?prev:first ?first
    | value :: [], Some prev_e, Some first_e ->
      let last = Some { value; prev; next = Some first_e } in
      prev_e.next <- last;
      first_e.prev <- last;
      first
    | value :: tl, Some prev_e, first ->
      let next = Some { value; prev; next = None } in
      prev_e.next <- next;
      aux tl ?prev:next ?first
    | _ -> None
  in
  aux xs
;;

let empty = None

let value = function
  | None -> None
  | Some { value; _ } -> Some value
;;

let next = function
  | None -> None
  | Some { next; _ } -> next
;;

let prev = function
  | None -> None
  | Some { prev; _ } -> prev
;;
