(** Cyclic List.

    A {e Circular Doubly Linked List} designed for efficient bi-directional scrolling
    through a fixed collection. This module is immutable: build once and scroll
    as needed. It is not intended for mutation or more complex operations. *)

(** {1:cyclic-list Cyclic List} *)

(** The abstract type of a cyclic list. *)
type 'a t [@@deriving show]

(** [of_list alist] is the equivalent of [alist] as cyclic list. *)
val of_list : 'a list -> 'a t

val empty : 'a t
val value : 'a t -> 'a option
val next : 'a t -> 'a t
val prev : 'a t -> 'a t
