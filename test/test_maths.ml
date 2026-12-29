open! Core
open Figgie

let show mine =
  let belief = Belief.of_deal ~mine ~shown:[] in
  List.iter Suit.all ~f:(fun suit ->
    printf "%s %4.1f%%  " (Suit.symbol suit) (100. *. Belief.goal_probability belief suit));
  print_endline ""
;;

let%expect_test "what your hand says about the goal suit" =
  show (Per_suit.const 0);
  (* holding lots of spades suggests spades is the 12-card suit, so clubs pays *)
  show { spades = 6; clubs = 2; hearts = 1; diamonds = 1 };
  (* eleven spades have been seen, so spades has 12 and clubs must be the goal *)
  show { spades = 11; clubs = 0; hearts = 0; diamonds = 0 };
  [%expect
    {|
    ♠ 25.0%  ♣ 25.0%  ♥ 25.0%  ♦ 25.0%
    ♠ 15.8%  ♣ 60.9%  ♥ 11.6%  ♦ 11.6%
    ♠  0.0%  ♣ 100.0%  ♥  0.0%  ♦  0.0%
    |}]
;;

let%expect_test "selling a card shows the table you held it" =
  let counter = Card_counter.create ~seat:0 ~players:4 in
  let trade buyer seller = { Trade.suit = Hearts; price = 5; buyer; seller } in
  let seen () = print_s [%sexp (Card_counter.shown counter : int Per_suit.t list)] in
  Card_counter.observe counter (trade 2 1);
  seen ();
  (* the same card moving on reveals nothing new *)
  Card_counter.observe counter (trade 3 2);
  seen ();
  [%expect
    {|
    (((spades 0) (clubs 0) (hearts 1) (diamonds 0))
     ((spades 0) (clubs 0) (hearts 0) (diamonds 0))
     ((spades 0) (clubs 0) (hearts 0) (diamonds 0)))
    (((spades 0) (clubs 0) (hearts 1) (diamonds 0))
     ((spades 0) (clubs 0) (hearts 0) (diamonds 0))
     ((spades 0) (clubs 0) (hearts 0) (diamonds 0)))
    |}]
;;

let%expect_test "one card shown says little, six say a lot" =
  let mine = { Per_suit.spades = 3; clubs = 3; hearts = 2; diamonds = 2 } in
  let hearts n = { (Per_suit.const 0) with hearts = n } in
  List.iter [ 0; 1; 6 ] ~f:(fun n ->
    let belief = Belief.of_deal ~mine ~shown:[ hearts n; hearts 0; hearts 0 ] in
    printf
      "%d shown: diamonds pay %4.1f%%\n"
      n
      (100. *. Belief.goal_probability belief Diamonds));
  [%expect
    {|
    0 shown: diamonds pay 21.1%
    1 shown: diamonds pay 21.6%
    6 shown: diamonds pay 68.9%
    |}]
;;

(* The same count made the slow way: hand out the unseen cards one at a time. *)
let%test_unit "counting deals matches listing them all" =
  let unseen = { Per_suit.spades = 3; clubs = 2; hearts = 2; diamonds = 1 } in
  let cards =
    List.concat_map Suit.all ~f:(fun suit ->
      List.init (Per_suit.get unseen suit) ~f:(fun _ -> suit))
  in
  let none = Per_suit.const 0 in
  let groups =
    [| { Belief.size = 3; floor = { none with spades = 1 } }
     ; { Belief.size = 2; floor = { none with hearts = 1; clubs = 1 } }
     ; { Belief.size = 3; floor = none }
    |]
  in
  let rec listed cards hands =
    match cards with
    | [] ->
      let fits =
        Array.for_all2_exn groups hands ~f:(fun { size; floor } held ->
          Per_suit.total held = size
          && List.for_all Suit.all ~f:(fun suit ->
            Per_suit.get held suit >= Per_suit.get floor suit))
      in
      Bool.to_int fits
    | suit :: rest ->
      List.sum
        (module Int)
        [ 0; 1; 2 ]
        ~f:(fun player ->
          let hands = Array.copy hands in
          hands.(player) <- Per_suit.update hands.(player) suit ~f:succ;
          listed rest hands)
  in
  [%test_result: float]
    (Belief.count_deals ~unseen ~groups)
    ~expect:(Float.of_int (listed cards (Array.create ~len:3 none)))
;;

(* The slow, obviously right way: put the goal cards into the other hands' slots in
   every possible way and count. *)
let by_counting ~mine ~goal_cards ~other_hands =
  let owner =
    Array.concat_mapi other_hands ~f:(fun player size -> Array.create ~len:size player)
  in
  let held = Array.map other_hands ~f:(Fn.const 0) in
  let share = ref 0. in
  let deals = ref 0 in
  let rec place ~from ~left =
    if left = 0
    then (
      incr deals;
      let most = Array.fold held ~init:0 ~f:Int.max in
      if mine > most
      then share := !share +. 1.
      else if mine = most
      then (
        let tied = Array.count held ~f:(fun n -> n = mine) in
        share := !share +. (1. /. Float.of_int (tied + 1))))
    else
      for slot = from to Array.length owner - left do
        let player = owner.(slot) in
        held.(player) <- held.(player) + 1;
        place ~from:(slot + 1) ~left:(left - 1);
        held.(player) <- held.(player) - 1
      done
  in
  place ~from:0 ~left:(goal_cards - mine);
  !share /. Float.of_int !deals
;;

let%test_unit "the bonus share matches counting every possible deal" =
  List.iter
    [ [| 4; 5; 3 |]; [| 3; 3; 3; 3 |] ]
    ~f:(fun other_hands ->
      for mine = 0 to 8 do
        let fast = Valuation.expected_share ~mine ~goal_cards:8 ~other_hands in
        let slow = by_counting ~mine ~goal_cards:8 ~other_hands in
        if Float.( > ) (Float.abs (fast -. slow)) 1e-9
        then raise_s [%message "differ" (mine : int) (fast : float) (slow : float)]
      done)
;;
