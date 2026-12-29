open! Core

(** What one player can see: their own hand and everything public. Bots get nothing
    else, so they cannot peek. *)
type t =
  { seat : int
  ; hand : int Per_suit.t
  ; chips : int
  ; market : Market.t
  ; hand_sizes : int array (** every trade is announced, so these are public *)
  }
[@@deriving sexp, bin_io]
