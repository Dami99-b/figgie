open! Core

type t =
  { twelve : Suit.t
  ; eight : Suit.t
  }
[@@deriving sexp, bin_io, compare, equal]

let all =
  List.concat_map Suit.all ~f:(fun twelve ->
    List.filter_map Suit.all ~f:(fun eight ->
      if Suit.equal twelve eight then None else Some { twelve; eight }))
;;

let goal t = Suit.partner t.twelve

let count t suit =
  if Suit.equal suit t.twelve then 12 else if Suit.equal suit t.eight then 8 else 10
;;

let random rng = List.nth_exn all (Random.State.int rng (List.length all))

let deal t ~players rng =
  Rules.check_players players;
  let cards =
    List.concat_map Suit.all ~f:(fun suit -> List.init (count t suit) ~f:(fun _ -> suit))
  in
  let shuffled = Array.of_list (List.permute cards ~random_state:rng) in
  let hand_size = Rules.deck_size / players in
  Array.init players ~f:(fun seat ->
    Array.sub shuffled ~pos:(seat * hand_size) ~len:hand_size
    |> Array.fold ~init:(Per_suit.const 0) ~f:(fun hand suit ->
      Per_suit.update hand suit ~f:succ))
;;
