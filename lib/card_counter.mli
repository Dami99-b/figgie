open! Core

(** Card counting from public information: a player who has sold more of a suit than
    they bought must have been dealt at least that many. *)
type t

val create : seat:int -> players:int -> t
val observe : t -> Trade.t -> unit

(** For each other player, in seat order, the cards they are known to have been dealt.
    Never more than the truth. *)
val shown : t -> int Per_suit.t list
