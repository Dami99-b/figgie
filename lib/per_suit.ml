open! Core

type 'a t =
  { spades : 'a
  ; clubs : 'a
  ; hearts : 'a
  ; diamonds : 'a
  }
[@@deriving sexp, bin_io, compare, equal]

let init f =
  { spades = f Suit.Spades
  ; clubs = f Suit.Clubs
  ; hearts = f Suit.Hearts
  ; diamonds = f Suit.Diamonds
  }
;;

let const value = init (fun _ -> value)

let get t (suit : Suit.t) =
  match suit with
  | Spades -> t.spades
  | Clubs -> t.clubs
  | Hearts -> t.hearts
  | Diamonds -> t.diamonds
;;

let set t (suit : Suit.t) value =
  match suit with
  | Spades -> { t with spades = value }
  | Clubs -> { t with clubs = value }
  | Hearts -> { t with hearts = value }
  | Diamonds -> { t with diamonds = value }
;;

let update t suit ~f = set t suit (f (get t suit))
let total t = t.spades + t.clubs + t.hearts + t.diamonds
