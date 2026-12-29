open! Core
open! Async
open Figgie

(* A terminal player. It prints what the server sends and passes commands back. *)

let help =
  "commands: b s 5 (bid $5 for spades)  o h 9 (offer a heart at $9)\n\
  \          buy c  sell d  (take the price on screen)      suits: s c h d"
;;

let render_table ~names ~(view : View.t) ~seconds_left ~news =
  printf
    "\n%s\n%d:%02d left   your chips $%d\n"
    news
    (seconds_left / 60)
    (seconds_left % 60)
    view.chips;
  printf "  suit  you hold   best bid        best offer\n";
  List.iter Suit.all ~f:(fun suit ->
    let book : Market.Book.t = Per_suit.get view.market suit in
    let quote = function
      | None -> "-"
      | Some { Market.Quote.seat; price } -> sprintf "$%d %s" price names.(seat)
    in
    printf
      "  %s     %4d       %-14s  %-14s\n"
      (Suit.symbol suit)
      (Per_suit.get view.hand suit)
      (quote book.bid)
      (quote book.offer));
  printf "> %!"
;;

let render_finished ~(deck : Deck.t) ~results =
  let goal = Deck.goal deck in
  printf
    "\nTime. %s had 12 cards, so %s was the goal suit (%d cards).\n"
    (Suit.symbol deck.twelve)
    (Suit.symbol goal)
    (Deck.count deck goal);
  List.iter results ~f:(fun { Protocol.Update.name; goal_cards; cents } ->
    printf "  %-10s %2d goal cards  %+8.2f\n" name goal_cards (Float.of_int cents /. 100.))
;;

let rec read_commands connection =
  match%bind Reader.read_line (Lazy.force Reader.stdin) with
  | `Eof -> return ()
  | `Ok line ->
    let%bind () =
      match Action.of_string line with
      | None ->
        printf "%s\n> %!" help;
        return ()
      | Some action ->
        (match%map Rpc.Rpc.dispatch Protocol.act connection action with
         | Ok (Ok ()) -> ()
         | Ok (Error reject) -> printf "refused: %s\n> %!" (Reject.to_string reject)
         | Error error -> print_s [%sexp (error : Error.t)])
    in
    read_commands connection
;;

(* Returns when the server has finished the round. *)
let run ~host ~port ~name =
  let%bind connection =
    Rpc.Connection.client (Tcp.Where_to_connect.of_host_and_port { host; port })
    >>| Result.ok_exn
  in
  let%bind updates, _id = Rpc.Pipe_rpc.dispatch_exn Protocol.join connection name in
  printf "waiting for the table to fill...\n%!";
  don't_wait_for (read_commands connection);
  let names = ref [||] in
  Pipe.iter_without_pushback updates ~f:(function
    | Seated { seat; names = seated } ->
      names := seated;
      printf "\nyou are %s. %s\n" seated.(seat) help
    | Table { view; seconds_left; news } ->
      render_table ~names:!names ~view ~seconds_left ~news
    | Finished { deck; results } -> render_finished ~deck ~results)
;;
