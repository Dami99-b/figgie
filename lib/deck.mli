open! Core

(** Which suit has 12 cards and which has 8. The other two have 10. *)
type t =
  { twelve : Suit.t
  ; eight : Suit.t
  }
[@@deriving sexp, bin_io, compare, equal]

(** All 12 possible decks. Each is equally likely. *)
val all : t list

(** The only suit worth anything: the other suit of the 12-card suit's colour. *)
val goal : t -> Suit.t

val count : t -> Suit.t -> int
val random : Random.State.t -> t

(** Shuffle and deal every card. Element [i] is player [i]'s hand. *)
val deal : t -> players:int -> Random.State.t -> int Per_suit.t array
