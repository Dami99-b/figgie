open! Core

(** One round of Figgie: the deal, the market and the settlement. There is no clock and
    no network here, so every rule can be tested directly. *)
type t

val create : deck:Deck.t -> players:int -> Random.State.t -> t

(** Deal exact hands instead of shuffling. Raises if they don't add up to the deck. *)
val of_hands : deck:Deck.t -> int Per_suit.t array -> t

(** Whether the rules allow [action] from the player who sees [view]. *)
val legal : View.t -> Action.t -> bool

val apply : t -> seat:int -> Action.t -> (Event.t, Reject.t) Result.t
val view : t -> seat:int -> View.t
val deck : t -> Deck.t

(** Each seat's profit or loss for the round in cents, ante included. Sums to zero. *)
val settle : t -> int array
