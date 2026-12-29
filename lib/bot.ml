open! Core

module Kind = struct
  type t =
    | Noise
    | Hand_only
    | Card_counter
  [@@deriving sexp, compare, equal, enumerate]

  let name = function
    | Noise -> "noise"
    | Hand_only -> "hand-only"
    | Card_counter -> "card-counter"
  ;;
end

type brain =
  | Random_trader
  | Fixed_belief of Belief.t
  | Counting of
      { counter : Card_counter.t
      ; mine : int Per_suit.t (* my hand as dealt *)
      ; mutable shown : int Per_suit.t list
      ; mutable belief : Belief.t
      }

type t =
  { brain : brain
  ; rng : Random.State.t
  }

let create (kind : Kind.t) ~rng ~(dealt : View.t) =
  let brain =
    match kind with
    | Noise -> Random_trader
    | Hand_only -> Fixed_belief (Belief.of_deal ~mine:dealt.hand ~shown:[])
    | Card_counter ->
      let players = Array.length dealt.hand_sizes in
      Counting
        { counter = Card_counter.create ~seat:dealt.seat ~players
        ; mine = dealt.hand
        ; shown = []
        ; belief = Belief.of_deal ~mine:dealt.hand ~shown:[]
        }
  in
  { brain; rng }
;;

let belief t =
  match t.brain with
  | Random_trader -> None
  | Fixed_belief belief -> Some belief
  | Counting { belief; _ } -> Some belief
;;

let observe t trade =
  match t.brain with
  | Random_trader | Fixed_belief _ -> ()
  | Counting state ->
    Card_counter.observe state.counter trade;
    let shown = Card_counter.shown state.counter in
    (* most trades reveal nothing new, and then the answer can't change *)
    if not ([%equal: int Per_suit.t list] shown state.shown)
    then (
      state.shown <- shown;
      state.belief <- Belief.of_deal ~mine:state.mine ~shown)
;;

let random_suit rng = List.nth_exn Suit.all (Random.State.int rng (List.length Suit.all))

let random_action rng : Action.t =
  let suit = random_suit rng in
  let price = 1 + Random.State.int rng 15 in
  match Random.State.int rng 4 with
  | 0 -> Bid { suit; price }
  | 1 -> Offer { suit; price = price + 3 }
  | 2 -> Buy suit
  | _ -> Sell suit
;;

(* Dollars of expected profit a value bot wants before it trades. *)
let edge = 1.

(* Take a mispriced quote if there is one; otherwise improve one side of the market,
   never past what the card is worth to us. *)
let trade_on_value t belief (view : View.t) : Action.t option =
  let suit = random_suit t.rng in
  let { Market.Book.bid; offer } = Per_suit.get view.market suit in
  let holding = Per_suit.get view.hand suit in
  let most_we_pay =
    Float.iround_down_exn (Valuation.buy_value belief view suit -. edge)
  in
  let least_we_take =
    Float.iround_up_exn (Valuation.sell_value belief view suit +. edge)
  in
  let theirs (quote : Market.Quote.t option) =
    Option.filter quote ~f:(fun quote -> quote.seat <> view.seat)
  in
  match theirs offer, theirs bid with
  | Some offer, _ when offer.price <= most_we_pay -> Some (Buy suit)
  | _, Some bid when holding > 0 && bid.price >= least_we_take -> Some (Sell suit)
  | _ ->
    if Random.State.bool t.rng
    then (
      (* a dollar over the best bid, or a little under our limit if there is none *)
      let price =
        match bid with
        | None -> Some (Int.max 1 (most_we_pay - Random.State.int t.rng 4))
        | Some best -> Option.some_if (best.seat <> view.seat) (best.price + 1)
      in
      Option.bind price ~f:(fun price ->
        Option.some_if (price <= most_we_pay) (Action.Bid { suit; price })))
    else (
      let price =
        match offer with
        | None -> Some (Int.max 1 least_we_take + Random.State.int t.rng 4)
        | Some best -> Option.some_if (best.seat <> view.seat) (best.price - 1)
      in
      Option.bind price ~f:(fun price ->
        Option.some_if (price >= least_we_take) (Action.Offer { suit; price })))
;;

let act t view =
  let action =
    match belief t with
    | None -> Some (random_action t.rng)
    | Some belief -> trade_on_value t belief view
  in
  Option.filter action ~f:(Round.legal view)
;;
