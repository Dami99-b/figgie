open! Core

type t =
  | Spades
  | Clubs
  | Hearts
  | Diamonds
[@@deriving sexp, bin_io, compare, equal, enumerate]

(** The other suit of the same colour. *)
val partner : t -> t

val symbol : t -> string
val of_letter : char -> t option
