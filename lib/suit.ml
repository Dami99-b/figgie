open! Core

type t =
  | Spades
  | Clubs
  | Hearts
  | Diamonds
[@@deriving sexp, bin_io, compare, equal, enumerate]

let partner = function
  | Spades -> Clubs
  | Clubs -> Spades
  | Hearts -> Diamonds
  | Diamonds -> Hearts
;;

let symbol = function
  | Spades -> "♠"
  | Clubs -> "♣"
  | Hearts -> "♥"
  | Diamonds -> "♦"
;;

let of_letter = function
  | 's' -> Some Spades
  | 'c' -> Some Clubs
  | 'h' -> Some Hearts
  | 'd' -> Some Diamonds
  | _ -> None
;;
