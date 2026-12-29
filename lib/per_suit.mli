open! Core

(** One value for each suit, so a lookup can never fail. *)
type 'a t =
  { spades : 'a
  ; clubs : 'a
  ; hearts : 'a
  ; diamonds : 'a
  }
[@@deriving sexp, bin_io, compare, equal]

val init : (Suit.t -> 'a) -> 'a t
val const : 'a -> 'a t
val get : 'a t -> Suit.t -> 'a
val set : 'a t -> Suit.t -> 'a -> 'a t
val update : 'a t -> Suit.t -> f:('a -> 'a) -> 'a t
val total : int t -> int
