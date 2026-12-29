open! Core

(** What a card is worth: the $10 a goal card pays, plus how much it moves your share of
    the bonus for holding the most goal cards. *)

(** Expected share of that bonus for a player holding [mine] goal cards while the other
    [goal_cards - mine] are spread at random over the other players' hands. *)
val expected_share : mine:int -> goal_cards:int -> other_hands:int array -> float

(** Expected dollar value of one more card of this suit. *)
val buy_value : Belief.t -> View.t -> Suit.t -> float

(** Expected dollar value given up by parting with one card of this suit. *)
val sell_value : Belief.t -> View.t -> Suit.t -> float
