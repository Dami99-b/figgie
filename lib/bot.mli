open! Core

module Kind : sig
  type t =
    | Noise (** quotes and trades at random *)
    | Hand_only (** values cards from its own deal and never updates *)
    | Card_counter (** also learns from every trade at the table *)
  [@@deriving sexp, compare, equal, enumerate]

  val name : t -> string
end

type t

(** [dealt] is what the bot sees just after the deal. All randomness comes from [rng],
    so a seed replays a game exactly. *)
val create : Kind.t -> rng:Random.State.t -> dealt:View.t -> t

(** The bot's move, if it has one. It is always legal for [View.t]. *)
val act : t -> View.t -> Action.t option

val observe : t -> Trade.t -> unit

(** What the bot believes about the deck. [None] for [Noise]. *)
val belief : t -> Belief.t option
