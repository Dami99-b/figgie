open! Core

type t =
  | Bid of
      { suit : Suit.t
      ; price : int
      }
  | Offer of
      { suit : Suit.t
      ; price : int
      }
  | Buy of Suit.t
  | Sell of Suit.t
[@@deriving sexp, bin_io, compare, equal]

(** Terminal commands: [b s 5] bids $5 for spades, [o h 9] offers a heart at $9,
    [buy c] and [sell d] take the price on screen. *)
let of_string line =
  let suit word =
    match String.to_list (String.lowercase word) with
    | [ letter ] -> Suit.of_letter letter
    | _ -> None
  in
  let quoted letter price ~f =
    Option.map2 (suit letter) (Option.try_with (fun () -> Int.of_string price)) ~f
  in
  match
    String.split (String.strip line) ~on:' ' |> List.filter ~f:(Fn.non String.is_empty)
  with
  | [ ("b" | "bid"); s; price ] ->
    quoted s price ~f:(fun suit price -> Bid { suit; price })
  | [ ("o" | "offer"); s; price ] ->
    quoted s price ~f:(fun suit price -> Offer { suit; price })
  | [ "buy"; s ] -> Option.map (suit s) ~f:(fun suit -> Buy suit)
  | [ "sell"; s ] -> Option.map (suit s) ~f:(fun suit -> Sell suit)
  | _ -> None
;;
