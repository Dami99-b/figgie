open! Core
open! Async
open Figgie

module Config = struct
  type t =
    { players : int
    ; humans : int
    ; seconds : int
    ; bot_kind : Bot.Kind.t
    ; bot_pace : Time_float.Span.t (** average time between one bot's moves *)
    ; seed : int
    }
end

(* One table playing one round. Async runs on a single thread, so moves from people and
   bots are applied one at a time without any locks. *)
type t =
  { config : Config.t
  ; rng : Random.State.t
  ; names : string array
  ; clients : Protocol.Update.t Pipe.Writer.t option array
  ; mutable joined : int
  ; full : unit Ivar.t
  ; mutable round : Round.t option
  ; mutable bots : (int * Bot.t) list
  ; mutable ends_at : Time_float.t
  }

module Connection_state = struct
  type t = { mutable seat : int option }
end

let send t ~seat update =
  Option.iter t.clients.(seat) ~f:(fun writer ->
    Pipe.write_without_pushback_if_open writer update)
;;

let broadcast t round ~news =
  let seconds_left =
    Time_float.diff t.ends_at (Time_float.now ())
    |> Time_float.Span.to_sec
    |> Float.iround_nearest_exn
    |> Int.max 0
  in
  Array.iteri t.clients ~f:(fun seat _ ->
    send t ~seat (Table { view = Round.view round ~seat; seconds_left; news }))
;;

let describe t (event : Event.t) =
  match event with
  | Quoted { seat; side = Bid; suit; price } ->
    sprintf "%s bids $%d for %s" t.names.(seat) price (Suit.symbol suit)
  | Quoted { seat; side = Offer; suit; price } ->
    sprintf "%s offers %s at $%d" t.names.(seat) (Suit.symbol suit) price
  | Traded { suit; price; buyer; seller } ->
    sprintf
      "TRADE: %s bought %s from %s for $%d (all quotes cleared)"
      t.names.(buyer)
      (Suit.symbol suit)
      t.names.(seller)
      price
;;

let move t ~seat action : (unit, Reject.t) Result.t =
  match t.round with
  | None -> Error Round_over
  | Some round ->
    (match Round.apply round ~seat action with
     | Error reject -> Error reject
     | Ok event ->
       (match event with
        | Traded trade -> List.iter t.bots ~f:(fun (_, bot) -> Bot.observe bot trade)
        | Quoted _ -> ());
       broadcast t round ~news:(describe t event);
       Ok ())
;;

(* A bot looks at the table every so often, at its own irregular pace. *)
let rec run_bot t ~seat bot =
  let pause =
    Time_float.Span.scale t.config.bot_pace (0.5 +. Random.State.float t.rng 1.0)
  in
  let%bind () = Clock.after pause in
  match t.round with
  | None -> return ()
  | Some round ->
    Option.iter
      (Bot.act bot (Round.view round ~seat))
      ~f:(fun action -> ignore (move t ~seat action : (unit, Reject.t) Result.t));
    run_bot t ~seat bot
;;

let play_round t =
  let { Config.players; humans; seconds; bot_kind; _ } = t.config in
  let round = Round.create ~deck:(Deck.random t.rng) ~players t.rng in
  t.round <- Some round;
  t.bots
  <- List.map (List.range humans players) ~f:(fun seat ->
       seat, Bot.create bot_kind ~rng:t.rng ~dealt:(Round.view round ~seat));
  t.ends_at <- Time_float.add (Time_float.now ()) (Time_float.Span.of_int_sec seconds);
  Array.iteri t.clients ~f:(fun seat _ ->
    send t ~seat (Seated { seat; names = Array.copy t.names }));
  broadcast t round ~news:"cards dealt, trading is open";
  List.iter t.bots ~f:(fun (seat, bot) -> don't_wait_for (run_bot t ~seat bot));
  let%map () = Clock.after (Time_float.Span.of_int_sec seconds) in
  t.round <- None;
  let deck = Round.deck round in
  let cents = Round.settle round in
  let results =
    List.init players ~f:(fun seat ->
      let hand = (Round.view round ~seat).View.hand in
      { Protocol.Update.name = t.names.(seat)
      ; goal_cards = Per_suit.get hand (Deck.goal deck)
      ; cents = cents.(seat)
      })
  in
  Array.iteri t.clients ~f:(fun seat _ -> send t ~seat (Finished { deck; results }));
  Array.iter t.clients ~f:(Option.iter ~f:Pipe.close)
;;

(* People take the first seats, in the order they arrive. *)
let join t (connection : Connection_state.t) name =
  if t.joined >= t.config.humans || Option.is_some connection.seat
  then return (Error (Error.of_string "there is no seat for you at this table"))
  else (
    let seat = t.joined in
    let reader, writer = Pipe.create () in
    t.joined <- t.joined + 1;
    t.names.(seat) <- name;
    t.clients.(seat) <- Some writer;
    connection.seat <- Some seat;
    if t.joined = t.config.humans then Ivar.fill_if_empty t.full ();
    return (Ok reader))
;;

let implementations t =
  Rpc.Implementations.create_exn
    ~on_unknown_rpc:`Close_connection
    ~implementations:
      [ Rpc.Pipe_rpc.implement Protocol.join (fun connection name ->
          join t connection name)
      ; Rpc.Rpc.implement' Protocol.act (fun (connection : Connection_state.t) action ->
          match connection.seat with
          | None -> Error Reject.Round_over
          | Some seat -> move t ~seat action)
      ]
;;

(* Listen, wait for the people, play one round, then shut down. Returns the port it is
   listening on and a deferred that is determined when the round is finished. *)
let start (config : Config.t) ~where_to_listen =
  Rules.check_players config.players;
  let t =
    { config
    ; rng = Random.State.make [| config.seed |]
    ; names = Array.init config.players ~f:(fun seat -> sprintf "bot-%d" seat)
    ; clients = Array.create ~len:config.players None
    ; joined = 0
    ; full = Ivar.create ()
    ; round = None
    ; bots = []
    ; ends_at = Time_float.now ()
    }
  in
  let%map server =
    Rpc.Connection.serve
      ~implementations:(implementations t)
      ~initial_connection_state:(fun _ _ -> { Connection_state.seat = None })
      ~where_to_listen
      ()
  in
  let finished =
    let%bind () = if config.humans = 0 then return () else Ivar.read t.full in
    let%bind () = play_round t in
    (* give the last message time to arrive *)
    let%bind () = Clock.after (Time_float.Span.of_sec 0.5) in
    Tcp.Server.close server
  in
  Tcp.Server.listening_on server, finished
;;
