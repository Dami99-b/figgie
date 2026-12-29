open! Core
open Figgie

(* Spades has 12 cards, so clubs is the goal suit. Hearts has 8. *)
let deck = { Deck.twelve = Spades; eight = Hearts }
let hand spades clubs hearts diamonds = { Per_suit.spades; clubs; hearts; diamonds }

let table () =
  Round.of_hands ~deck [| hand 3 4 2 1; hand 3 3 2 2; hand 3 2 2 3; hand 3 1 2 4 |]
;;

let act round seat action =
  match Round.apply round ~seat action with
  | Ok event -> print_s [%sexp (event : Event.t)]
  | Error reject -> printf "refused: %s\n" (Reject.to_string reject)
;;

let dollars cents = Array.map cents ~f:(fun c -> Float.of_int c /. 100.)

let%expect_test "a trade clears every quote in every suit" =
  let round = table () in
  act round 0 (Offer { suit = Hearts; price = 9 });
  act round 1 (Bid { suit = Clubs; price = 5 });
  act round 2 (Sell Clubs);
  act round 3 (Buy Hearts);
  [%expect
    {|
    (Quoted (seat 0) (side Offer) (suit Hearts) (price 9))
    (Quoted (seat 1) (side Bid) (suit Clubs) (price 5))
    (Traded ((suit Clubs) (price 5) (buyer 1) (seller 2)))
    refused: there is no quote to take
    |}]
;;

let%expect_test "a bid at or above the offer trades at the offer's price" =
  let round = table () in
  act round 0 (Offer { suit = Clubs; price = 7 });
  act round 1 (Bid { suit = Clubs; price = 12 });
  [%expect
    {|
    (Quoted (seat 0) (side Offer) (suit Clubs) (price 7))
    (Traded ((suit Clubs) (price 7) (buyer 1) (seller 0)))
    |}]
;;

let%expect_test "what the table refuses" =
  let round = table () in
  act round 0 (Bid { suit = Clubs; price = 6 });
  act round 1 (Bid { suit = Clubs; price = 6 });
  act round 0 (Sell Clubs);
  act round 0 (Offer { suit = Clubs; price = 5 });
  act round 1 (Buy Spades);
  act round 1 (Offer { suit = Spades; price = 0 });
  act round 1 (Bid { suit = Spades; price = 1000 });
  [%expect
    {|
    (Quoted (seat 0) (side Bid) (suit Clubs) (price 6))
    refused: you must beat the current $6
    refused: that is your own quote
    refused: that is your own quote
    refused: there is no quote to take
    refused: the price must be at least $1
    refused: you don't have enough chips
    |}]
;;

let%expect_test "the majority holder takes what is left of the pot" =
  let round = table () in
  print_s [%sexp (dollars (Round.settle round) : float array)];
  [%expect {| (90 -20 -30 -40) |}]
;;

let%expect_test "a tie splits the bonus to the cent" =
  let round =
    Round.of_hands ~deck [| hand 3 3 2 2; hand 3 3 2 2; hand 3 3 2 2; hand 3 1 2 4 |]
  in
  print_s [%sexp (dollars (Round.settle round) : float array)];
  [%expect {| (13.34 13.33 13.33 -40) |}]
;;

(* Five spades make clubs the likely goal, so seat 0 wants clubs without holding any. *)
let%expect_test "a bot with none of a suit still outbids for it" =
  let round =
    Round.of_hands ~deck [| hand 5 0 2 3; hand 2 4 2 2; hand 2 3 2 3; hand 3 3 2 2 |]
  in
  act round 1 (Bid { suit = Clubs; price = 1 });
  let view = Round.view round ~seat:0 in
  let bot = Bot.create Hand_only ~rng:(Random.State.make [| 1 |]) ~dealt:view in
  let raised =
    List.find_map (List.range 0 100) ~f:(fun _ ->
      match Bot.act bot view with
      | Some (Bid { suit = Clubs; price }) -> Some price
      | _ -> None)
  in
  print_s [%message (raised : int option)];
  [%expect
    {|
    (Quoted (seat 1) (side Bid) (suit Clubs) (price 1))
    (raised (2))
    |}]
;;

(* Hundreds of whole games between every kind of bot. *)
let%test_unit "no card or chip is ever created, and the counter is never fooled" =
  for seed = 1 to 300 do
    let rng = Random.State.make [| seed |] in
    let players = if seed % 2 = 0 then 4 else 5 in
    let deck = Deck.random rng in
    let round = Round.create ~deck ~players rng in
    let bots =
      Array.init players ~f:(fun seat ->
        let kind = List.nth_exn Bot.Kind.all (seat % List.length Bot.Kind.all) in
        Bot.create kind ~rng ~dealt:(Round.view round ~seat))
    in
    let dealt = Array.init players ~f:(fun seat -> (Round.view round ~seat).View.hand) in
    let counters =
      Array.init players ~f:(fun seat -> Card_counter.create ~seat ~players)
    in
    for _ = 1 to 300 do
      let seat = Random.State.int rng players in
      Option.iter
        (Bot.act bots.(seat) (Round.view round ~seat))
        ~f:(fun action ->
          match Round.apply round ~seat action with
          | Error reject ->
            raise_s
              [%message "a bot broke the rules" (action : Action.t) (reject : Reject.t)]
          | Ok (Quoted _) -> ()
          | Ok (Traded trade) ->
            Array.iter bots ~f:(fun bot -> Bot.observe bot trade);
            Array.iter counters ~f:(fun counter -> Card_counter.observe counter trade))
    done;
    let views = Array.init players ~f:(fun seat -> Round.view round ~seat) in
    List.iter Suit.all ~f:(fun suit ->
      [%test_result: int]
        (Array.sum (module Int) views ~f:(fun v -> Per_suit.get v.View.hand suit))
        ~expect:(Deck.count deck suit));
    (* what a counter claims each player was dealt is never more than they were *)
    Array.iteri counters ~f:(fun me counter ->
      let others = List.filter (List.range 0 players) ~f:(fun seat -> seat <> me) in
      List.iter2_exn others (Card_counter.shown counter) ~f:(fun seat shown ->
        List.iter Suit.all ~f:(fun suit ->
          assert (Per_suit.get shown suit <= Per_suit.get dealt.(seat) suit))));
    [%test_result: int]
      (Array.sum (module Int) views ~f:(fun v -> v.View.chips))
      ~expect:((players * 350) - 200);
    [%test_result: int] (Array.sum (module Int) (Round.settle round) ~f:Fn.id) ~expect:0
  done
;;
