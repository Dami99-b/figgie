open! Core

let pot = 200
let goal_card_value = 10
let starting_chips = 350
let deck_size = 40

let check_players players =
  match players with
  | 4 | 5 -> ()
  | _ -> raise_s [%message "Figgie is played by 4 or 5" (players : int)]
;;

let ante ~players = pot / players
