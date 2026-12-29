open! Core

type t =
  { deck : Deck.t
  ; hands : int Per_suit.t array
  ; chips : int array
  ; mutable market : Market.t
  }

(* What an allowed action does to the table. *)
type outcome =
  | Post of Event.Side.t * Suit.t * int
  | Take of Trade.t

let of_hands ~deck hands =
  let players = Array.length hands in
  Rules.check_players players;
  List.iter Suit.all ~f:(fun suit ->
    let dealt = Array.sum (module Int) hands ~f:(fun hand -> Per_suit.get hand suit) in
    if dealt <> Deck.count deck suit
    then raise_s [%message "hands don't add up to the deck" (deck : Deck.t)]);
  { deck
  ; hands = Array.copy hands
  ; chips = Array.create ~len:players (Rules.starting_chips - Rules.ante ~players)
  ; market = Market.empty
  }
;;

let create ~deck ~players rng = of_hands ~deck (Deck.deal deck ~players rng)
let deck t = t.deck

let view t ~seat =
  { View.seat
  ; hand = t.hands.(seat)
  ; chips = t.chips.(seat)
  ; market = t.market
  ; hand_sizes = Array.map t.hands ~f:Per_suit.total
  }
;;

let buy (view : View.t) suit (from : Market.Quote.t) =
  if from.seat = view.seat
  then Error Reject.Own_quote
  else if from.price > view.chips
  then Error Reject.Not_enough_chips
  else Ok (Take { Trade.suit; price = from.price; buyer = view.seat; seller = from.seat })
;;

let sell (view : View.t) suit (into : Market.Quote.t) =
  if into.seat = view.seat
  then Error Reject.Own_quote
  else if Per_suit.get view.hand suit = 0
  then Error Reject.No_card_to_sell
  else Ok (Take { Trade.suit; price = into.price; buyer = into.seat; seller = view.seat })
;;

(* The single place where the rules live: [apply] and the bots both use it. *)
let check (view : View.t) (action : Action.t) =
  let book suit : Market.Book.t = Per_suit.get view.market suit in
  match action with
  | Buy suit ->
    (match (book suit).offer with
     | None -> Error Reject.Nothing_to_take
     | Some from -> buy view suit from)
  | Sell suit ->
    (match (book suit).bid with
     | None -> Error Reject.Nothing_to_take
     | Some into -> sell view suit into)
  | Bid { suit; price } ->
    if price <= 0
    then Error Reject.Price_must_be_positive
    else if price > view.chips
    then Error Reject.Not_enough_chips
    else (
      match book suit with
      (* A bid at or above the offer trades at the offer: you never pay more. *)
      | { offer = Some from; _ } when price >= from.price -> buy view suit from
      | { bid = Some best; _ } when price <= best.price ->
        Error (Reject.Does_not_improve { best = best.price })
      | _ -> Ok (Post (Bid, suit, price)))
  | Offer { suit; price } ->
    if price <= 0
    then Error Reject.Price_must_be_positive
    else if Per_suit.get view.hand suit = 0
    then Error Reject.No_card_to_sell
    else (
      match book suit with
      | { bid = Some into; _ } when price <= into.price -> sell view suit into
      | { offer = Some best; _ } when price >= best.price ->
        Error (Reject.Does_not_improve { best = best.price })
      | _ -> Ok (Post (Offer, suit, price)))
;;

let legal view action = Result.is_ok (check view action)

let execute t ({ suit; price; buyer; seller } as trade : Trade.t) =
  t.chips.(buyer) <- t.chips.(buyer) - price;
  t.chips.(seller) <- t.chips.(seller) + price;
  t.hands.(buyer) <- Per_suit.update t.hands.(buyer) suit ~f:succ;
  t.hands.(seller) <- Per_suit.update t.hands.(seller) suit ~f:pred;
  (* The rule that makes Figgie fast: one trade clears every quote in every suit. *)
  t.market <- Market.empty;
  Event.Traded trade
;;

let apply t ~seat action =
  match check (view t ~seat) action with
  | Error _ as error -> error
  | Ok (Take trade) -> Ok (execute t trade)
  | Ok (Post (side, suit, price)) ->
    let quote = Some { Market.Quote.seat; price } in
    let book = Per_suit.get t.market suit in
    let book : Market.Book.t =
      match side with
      | Bid -> { book with bid = quote }
      | Offer -> { book with offer = quote }
    in
    t.market <- Per_suit.set t.market suit book;
    Ok (Event.Quoted { seat; side; suit; price })
;;

let settle t =
  let goal = Deck.goal t.deck in
  let goal_cards = Array.map t.hands ~f:(fun hand -> Per_suit.get hand goal) in
  let most = Array.fold goal_cards ~init:0 ~f:Int.max in
  let winners = Array.count goal_cards ~f:(fun held -> held = most) in
  let bonus = 100 * (Rules.pot - (Rules.goal_card_value * Deck.count t.deck goal)) in
  (* An uneven split leaves a few cents over; the first winners get one each. *)
  let leftover = ref (bonus % winners) in
  Array.mapi goal_cards ~f:(fun seat held ->
    let share =
      if held < most
      then 0
      else if !leftover > 0
      then (
        decr leftover;
        (bonus / winners) + 1)
      else bonus / winners
    in
    (100 * (t.chips.(seat) - Rules.starting_chips + (Rules.goal_card_value * held)))
    + share)
;;
