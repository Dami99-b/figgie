open! Core

type t =
  { seat : int
  ; bought : int Per_suit.t array (* net cards bought, per seat *)
  ; shown : int Per_suit.t array (* the furthest each seat has been below zero *)
  }

let create ~seat ~players =
  { seat
  ; bought = Array.create ~len:players (Per_suit.const 0)
  ; shown = Array.create ~len:players (Per_suit.const 0)
  }
;;

let observe t ({ suit; buyer; seller; price = _ } : Trade.t) =
  let move seat change =
    t.bought.(seat) <- Per_suit.update t.bought.(seat) suit ~f:(fun n -> n + change);
    let owed = -Per_suit.get t.bought.(seat) suit in
    t.shown.(seat) <- Per_suit.update t.shown.(seat) suit ~f:(Int.max owed)
  in
  move buyer 1;
  move seller (-1)
;;

let shown t = List.filteri (Array.to_list t.shown) ~f:(fun seat _ -> seat <> t.seat)
