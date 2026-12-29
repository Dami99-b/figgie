open! Core

(** Why the table refused an action. *)
type t =
  | Price_must_be_positive
  | Not_enough_chips
  | No_card_to_sell
  | Does_not_improve of { best : int }
  | Nothing_to_take
  | Own_quote
  | Round_over
[@@deriving sexp, bin_io, compare, equal]

let to_string = function
  | Price_must_be_positive -> "the price must be at least $1"
  | Not_enough_chips -> "you don't have enough chips"
  | No_card_to_sell -> "you have no card of that suit"
  | Does_not_improve { best } -> sprintf "you must beat the current $%d" best
  | Nothing_to_take -> "there is no quote to take"
  | Own_quote -> "that is your own quote"
  | Round_over -> "the round is not running"
;;
