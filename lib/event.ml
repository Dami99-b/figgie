open! Core

module Side = struct
  type t =
    | Bid
    | Offer
  [@@deriving sexp, bin_io, compare, equal]
end

type t =
  | Quoted of
      { seat : int
      ; side : Side.t
      ; suit : Suit.t
      ; price : int
      }
  | Traded of Trade.t
[@@deriving sexp, bin_io, compare, equal]
