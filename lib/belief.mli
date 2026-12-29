open! Core

(** How likely each of the 12 decks is, given what one player knows. *)
type t

(** [mine] is my hand as dealt. [shown] has one entry for each other player whose hand
    I know something about: cards they must have been dealt. With no entries this is
    what my own hand alone says. *)
val of_deal : mine:int Per_suit.t -> shown:int Per_suit.t list -> t

val to_list : t -> (Deck.t * float) list
val goal_probability : t -> Suit.t -> float

(** Binomial coefficient, 0 when [k] is out of range. [n] is at most 40. *)
val choose : int -> int -> float

(** Players still to be dealt [size] cards, at least [floor] of them already known. *)
type group =
  { size : int
  ; floor : int Per_suit.t
  }

(** The number of ways to deal the [unseen] cards so that each group gets its [size]
    and at least its [floor]. All cards of a group beyond the last are interchangeable,
    so the group sizes must add up to the number of unseen cards. *)
val count_deals : unseen:int Per_suit.t -> groups:group array -> float
