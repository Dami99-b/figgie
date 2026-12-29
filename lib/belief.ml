open! Core

type t = (Deck.t * float) list

(* Pascal's triangle, big enough for a 40-card deck. *)
let pascal =
  let size = Rules.deck_size + 1 in
  let table = Array.make_matrix ~dimx:size ~dimy:size 0. in
  for n = 0 to size - 1 do
    table.(n).(0) <- 1.;
    for k = 1 to n do
      table.(n).(k) <- table.(n - 1).(k - 1) +. table.(n - 1).(k)
    done
  done;
  table
;;

let choose n k = if k < 0 || k > n then 0. else pascal.(n).(k)

let factorial =
  let table = Array.create ~len:(Rules.deck_size + 1) 1. in
  for n = 1 to Rules.deck_size do
    table.(n) <- table.(n - 1) *. Float.of_int n
  done;
  fun n -> table.(n)
;;

type group =
  { size : int
  ; floor : int Per_suit.t
  }

(* Dynamic programming, one suit at a time. A state says how many cards each group but
   the last has received so far, written as one mixed-radix number. *)
let count_deals ~unseen ~groups =
  let last = Array.length groups - 1 in
  let strides = Array.create ~len:(last + 1) 1 in
  for i = 1 to last do
    strides.(i) <- strides.(i - 1) * (groups.(i - 1).size + 1)
  done;
  let states = strides.(last) in
  let table = ref (Array.create ~len:states 0.) in
  !table.(0) <- 1.;
  List.iter Suit.all ~f:(fun suit ->
    let cards = Per_suit.get unseen suit in
    let next = Array.create ~len:states 0. in
    let rec give group ~left ~state ~ways =
      let { size; floor } = groups.(group) in
      let floor = Per_suit.get floor suit in
      if group = last
      then (
        if left >= floor then next.(state) <- next.(state) +. (ways /. factorial left))
      else (
        let held = state / strides.(group) % (size + 1) in
        for n = floor to Int.min left (size - held) do
          give
            (group + 1)
            ~left:(left - n)
            ~state:(state + (n * strides.(group)))
            ~ways:(ways /. factorial n)
        done)
    in
    Array.iteri !table ~f:(fun state ways ->
      if Float.( > ) ways 0. then give 0 ~left:cards ~state ~ways:(ways *. factorial cards));
    table := next);
  (* the state where every group is full *)
  !table.(states - 1)
;;

(* Bayes with a uniform prior over the 12 decks. The likelihood is the chance of my
   hand, times the chance that the other players were dealt at least the cards they
   have since shown. *)
let of_deal ~mine ~shown =
  let hand_size = Per_suit.total mine in
  let known, unknown =
    List.partition_tf shown ~f:(fun floor -> Per_suit.total floor > 0)
  in
  let groups =
    (* players who have shown nothing can be dealt as one big hand *)
    let rest =
      match List.length unknown with
      | 0 -> []
      | n -> [ { size = n * hand_size; floor = Per_suit.const 0 } ]
    in
    Array.of_list (List.map known ~f:(fun floor -> { size = hand_size; floor }) @ rest)
  in
  let likelihood deck =
    let my_hand =
      List.fold Suit.all ~init:1. ~f:(fun acc suit ->
        acc *. choose (Deck.count deck suit) (Per_suit.get mine suit))
    in
    if Float.equal my_hand 0. || List.is_empty known
    then my_hand
    else (
      let unseen =
        Per_suit.init (fun suit -> Deck.count deck suit - Per_suit.get mine suit)
      in
      my_hand *. count_deals ~unseen ~groups)
  in
  let weighted = List.map Deck.all ~f:(fun deck -> deck, likelihood deck) in
  let total = List.sum (module Float) weighted ~f:snd in
  if Float.equal total 0. then raise_s [%message "no deck fits" (mine : int Per_suit.t)];
  List.map weighted ~f:(fun (deck, weight) -> deck, weight /. total)
;;

let to_list t = t

let goal_probability t suit =
  List.sum
    (module Float)
    t
    ~f:(fun (deck, probability) ->
      if Suit.equal (Deck.goal deck) suit then probability else 0.)
;;
