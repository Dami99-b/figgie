open! Core

module Quote = struct
  type t =
    { seat : int
    ; price : int
    }
  [@@deriving sexp, bin_io, compare, equal]
end

module Book = struct
  type t =
    { bid : Quote.t option
    ; offer : Quote.t option
    }
  [@@deriving sexp, bin_io, compare, equal]

  let empty = { bid = None; offer = None }
end

(** The best bid and best offer in each suit. *)
type t = Book.t Per_suit.t [@@deriving sexp, bin_io, compare, equal]

let empty : t = Per_suit.const Book.empty
