open! Core

(** One card changing hands. Every player hears about every trade. *)
type t =
  { suit : Suit.t
  ; price : int
  ; buyer : int
  ; seller : int
  }
[@@deriving sexp, bin_io, compare, equal]
