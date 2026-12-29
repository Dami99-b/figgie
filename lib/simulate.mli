open! Core

(** Running mean and 95% confidence interval. *)
module Stats : sig
  type t

  val create : unit -> t
  val add : t -> float -> unit
  val mean : t -> float
  val half_width : t -> float
end

type strategy =
  { kind : Bot.Kind.t
  ; profit : Stats.t (** dollars per round *)
  ; error : Stats.t
    (** Brier score of its goal-suit probabilities at the end of a round: 0 is perfect,
      lower is better *)
  ; calibration : (int * int) array
    (** bucket [i] holds [(times, hits)]: how often it gave a suit between [10i] and
      [10i + 10] percent, and how often that suit really was the goal *)
  }

type report =
  { rounds : int
  ; trades_per_round : float
  ; refused : int (** actions the table refused; bots should cause none *)
  ; strategies : strategy list
  }

(** Play [rounds] rounds of bots against each other. Seats are shuffled every round and
    each of the [turns] gives one random seat the chance to act. *)
val run : lineup:Bot.Kind.t list -> rounds:int -> turns:int -> seed:int -> report

val to_string : report -> string
