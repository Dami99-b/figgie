open! Core

let expected_share ~mine ~goal_cards ~other_hands =
  let spread = goal_cards - mine in
  let others = Array.length other_hands in
  let all_ways = Belief.choose (Array.sum (module Int) other_hands ~f:Fn.id) spread in
  (* Walk every split of the remaining goal cards between the other players, weighting
     each by the number of deals that produce it (multivariate hypergeometric). *)
  let rec walk player ~left ~ways ~best ~tied =
    let size = other_hands.(player) in
    let last = player = others - 1 in
    let sum = ref 0. in
    for held = if last then left else 0 to Int.min left size do
      let ways = ways *. Belief.choose size held in
      let tied = if held > best then 1 else if held = best then tied + 1 else tied in
      let best = Int.max best held in
      let share =
        if not last
        then walk (player + 1) ~left:(left - held) ~ways ~best ~tied
        else if mine > best
        then ways
        else if mine = best
        then ways /. Float.of_int (tied + 1)
        else 0.
      in
      sum := !sum +. share
    done;
    !sum
  in
  if Float.equal all_ways 0.
  then 0.
  else walk 0 ~left:spread ~ways:1. ~best:0 ~tied:0 /. all_ways
;;

(* Going from [mine] to [mine + 1] goal cards when the deck is [deck]. *)
let step ~deck ~mine ~other_hands =
  let goal_cards = Deck.count deck (Deck.goal deck) in
  if mine < 0 || mine >= goal_cards
  then 0.
  else (
    let bonus = Float.of_int (Rules.pot - (Rules.goal_card_value * goal_cards)) in
    let share mine = expected_share ~mine ~goal_cards ~other_hands in
    Float.of_int Rules.goal_card_value +. (bonus *. (share (mine + 1) -. share mine)))
;;

(* A card is only worth something in the decks where its suit is the goal. *)
let expected belief (view : View.t) suit ~mine =
  let other_hands = Array.filteri view.hand_sizes ~f:(fun seat _ -> seat <> view.seat) in
  List.sum
    (module Float)
    (Belief.to_list belief)
    ~f:(fun (deck, probability) ->
      if Float.( > ) probability 0. && Suit.equal (Deck.goal deck) suit
      then probability *. step ~deck ~mine ~other_hands
      else 0.)
;;

let buy_value belief view suit =
  expected belief view suit ~mine:(Per_suit.get view.hand suit)
;;

let sell_value belief view suit =
  expected belief view suit ~mine:(Per_suit.get view.hand suit - 1)
;;
