open! Core
open! Async
open Figgie

let bot_arg =
  Command.Arg_type.of_alist_exn
    (List.map Bot.Kind.all ~f:(fun kind -> Bot.Kind.name kind, kind))
;;

(* The flags that [play] and [serve] share. *)
let table_config =
  [%map_open.Command
    let players = flag "-players" (optional_with_default 4 int) ~doc:"N 4 or 5"
    and seconds =
      flag "-seconds" (optional_with_default 240 int) ~doc:"N length of the round"
    and bot_kind =
      flag
        "-bots"
        (optional_with_default Bot.Kind.Card_counter bot_arg)
        ~doc:"KIND noise, hand-only or card-counter"
    and pace =
      flag
        "-pace"
        (optional_with_default 6.0 float)
        ~doc:"SECONDS average time between one bot's moves"
    and seed = flag "-seed" (optional int) ~doc:"N play a particular deal again" in
    fun ~humans ->
      { Figgie_net.Server.Config.players
      ; humans
      ; seconds
      ; bot_kind
      ; bot_pace = Time_float.Span.of_sec pace
      ; seed =
          (match seed with
           | Some seed -> seed
           | None -> Random.State.int (Random.State.make_self_init ()) 1_000_000)
      }]
;;

let local port = Tcp.Where_to_listen.bind_to Localhost port

let play =
  Command.async
    ~summary:"Play one round against bots in your terminal"
    [%map_open.Command
      let config = table_config
      and name = flag "-name" (optional_with_default "you" string) ~doc:"NAME" in
      fun () ->
        let%bind port, finished =
          Figgie_net.Server.start
            (config ~humans:1)
            ~where_to_listen:(local On_port_chosen_by_os)
        in
        don't_wait_for finished;
        Figgie_net.Client.run ~host:"127.0.0.1" ~port ~name]
;;

let serve =
  Command.async
    ~summary:"Host a table that people join over the network"
    [%map_open.Command
      let config = table_config
      and humans = flag "-humans" (optional_with_default 2 int) ~doc:"N seats for people"
      and port = flag "-port" (optional_with_default 8383 int) ~doc:"PORT to listen on"
      and public =
        flag "-public" no_arg ~doc:" accept other machines, not only this one"
      in
      fun () ->
        let where_to_listen =
          if public
          then Tcp.Where_to_listen.bind_to All_addresses (On_port port)
          else local (On_port port)
        in
        let%bind port, finished =
          Figgie_net.Server.start (config ~humans) ~where_to_listen
        in
        printf "listening on port %d, waiting for %d\n%!" port humans;
        finished]
;;

let join =
  Command.async
    ~summary:"Sit down at a hosted table"
    [%map_open.Command
      let host = flag "-host" (optional_with_default "127.0.0.1" string) ~doc:"HOST"
      and port = flag "-port" (optional_with_default 8383 int) ~doc:"PORT"
      and name = flag "-name" (required string) ~doc:"NAME" in
      fun () -> Figgie_net.Client.run ~host ~port ~name]
;;

(* The tables behind the numbers in the README. *)
let standard_tables : Bot.Kind.t list list =
  [ [ Card_counter; Hand_only; Noise; Noise ]
  ; [ Card_counter; Hand_only; Hand_only; Hand_only ]
  ; [ Hand_only; Card_counter; Card_counter; Card_counter ]
  ]
;;

let sim =
  Command.async
    ~summary:"Play many rounds of bots against each other and report who makes money"
    [%map_open.Command
      let rounds =
        flag "-rounds" (optional_with_default 5_000 int) ~doc:"N rounds per table"
      and turns =
        flag "-turns" (optional_with_default 400 int) ~doc:"N chances to act per round"
      and seed =
        flag "-seed" (optional_with_default 1 int) ~doc:"N same seed, same results"
      and lineup = anon (sequence ("BOT" %: bot_arg)) in
      fun () ->
        let tables = if List.is_empty lineup then standard_tables else [ lineup ] in
        Deferred.List.iter ~how:`Sequential tables ~f:(fun lineup ->
          printf "\n%s\n" (String.concat ~sep:", " (List.map lineup ~f:Bot.Kind.name));
          printf "%s\n" (Simulate.to_string (Simulate.run ~lineup ~rounds ~turns ~seed));
          Writer.flushed (force Writer.stdout))]
;;

let () =
  Command_unix.run
    (Command.group
       ~summary:"Figgie, the card game about trading"
       [ "play", play; "serve", serve; "join", join; "sim", sim ])
;;
