open! Core

module Stats = struct
  type t =
    { mutable count : int
    ; mutable mean : float
    ; mutable squares : float (* Welford's running sum of squared differences *)
    }

  let create () = { count = 0; mean = 0.; squares = 0. }

  let add t x =
    t.count <- t.count + 1;
    let delta = x -. t.mean in
    t.mean <- t.mean +. (delta /. Float.of_int t.count);
    t.squares <- t.squares +. (delta *. (x -. t.mean))
  ;;

  let mean t = t.mean

  let half_width t =
    if t.count < 2
    then Float.infinity
    else
      1.96 *. Float.sqrt (t.squares /. Float.of_int (t.count - 1) /. Float.of_int t.count)
  ;;
end

type strategy =
  { kind : Bot.Kind.t
  ; profit : Stats.t
  ; error : Stats.t
  ; calibration : (int * int) array
  }

type report =
  { rounds : int
  ; trades_per_round : float
  ; refused : int
  ; strategies : strategy list
  }

let play_round ~rng ~kinds ~turns =
  let players = Array.length kinds in
  let round = Round.create ~deck:(Deck.random rng) ~players rng in
  let bots =
    Array.mapi kinds ~f:(fun seat kind ->
      Bot.create kind ~rng ~dealt:(Round.view round ~seat))
  in
  let trades = ref 0 in
  let refused = ref 0 in
  for _ = 1 to turns do
    let seat = Random.State.int rng players in
    match Bot.act bots.(seat) (Round.view round ~seat) with
    | None -> ()
    | Some action ->
      (match Round.apply round ~seat action with
       | Ok (Traded trade) ->
         incr trades;
         Array.iter bots ~f:(fun bot -> Bot.observe bot trade)
       | Ok (Quoted _) -> ()
       | Error _ -> incr refused)
  done;
  round, bots, !trades, !refused
;;

(* Scores one bot's final probabilities against the suit that really was the goal. *)
let score strategy belief ~goal =
  List.sum
    (module Float)
    Suit.all
    ~f:(fun suit ->
      let probability = Belief.goal_probability belief suit in
      let is_goal = Suit.equal suit goal in
      let bucket = Int.min 9 (Float.iround_down_exn (probability *. 10.)) in
      let times, hits = strategy.calibration.(bucket) in
      strategy.calibration.(bucket) <- times + 1, hits + Bool.to_int is_goal;
      Float.square (probability -. if is_goal then 1. else 0.))
;;

let run ~lineup ~rounds ~turns ~seed =
  let rng = Random.State.make [| seed |] in
  let strategies =
    List.dedup_and_sort lineup ~compare:Bot.Kind.compare
    |> List.map ~f:(fun kind ->
      { kind
      ; profit = Stats.create ()
      ; error = Stats.create ()
      ; calibration = Array.create ~len:10 (0, 0)
      })
  in
  let trades = ref 0 in
  let refused = ref 0 in
  for _ = 1 to rounds do
    (* shuffle the seats so that no strategy gets a positional edge *)
    let kinds = Array.of_list (List.permute lineup ~random_state:rng) in
    let round, bots, round_trades, round_refused = play_round ~rng ~kinds ~turns in
    trades := !trades + round_trades;
    refused := !refused + round_refused;
    let cents = Round.settle round in
    let goal = Deck.goal (Round.deck round) in
    List.iter strategies ~f:(fun strategy ->
      let seats =
        List.filter
          (List.range 0 (Array.length kinds))
          ~f:(fun seat -> Bot.Kind.equal kinds.(seat) strategy.kind)
      in
      (* one sample per round: the average over this strategy's seats, which are not
         independent of each other *)
      let average f =
        List.sum (module Float) seats ~f /. Float.of_int (List.length seats)
      in
      Stats.add strategy.profit (average (fun seat -> Float.of_int cents.(seat) /. 100.));
      let errors =
        List.filter_map seats ~f:(fun seat ->
          Option.map (Bot.belief bots.(seat)) ~f:(score strategy ~goal))
      in
      if not (List.is_empty errors)
      then
        Stats.add
          strategy.error
          (List.sum (module Float) errors ~f:Fn.id /. Float.of_int (List.length errors)))
  done;
  { rounds
  ; trades_per_round = Float.of_int !trades /. Float.of_int rounds
  ; refused = !refused
  ; strategies
  }
;;

let to_string { rounds; trades_per_round; refused; strategies } =
  let header =
    [ sprintf
        "%d rounds, %.1f trades per round, %d refused actions"
        rounds
        trades_per_round
        refused
    ; sprintf "%-13s %22s %14s" "strategy" "$ per round (95% CI)" "belief error"
    ]
  in
  let rows =
    List.map strategies ~f:(fun { kind; profit; error; calibration = _ } ->
      let error =
        match kind with
        | Noise -> "-"
        | Hand_only | Card_counter -> sprintf "%.3f" (Stats.mean error)
      in
      sprintf
        "%-13s %+12.2f +- %6.2f %14s"
        (Bot.Kind.name kind)
        (Stats.mean profit)
        (Stats.half_width profit)
        error)
  in
  let calibration =
    List.concat_map strategies ~f:(fun { kind; calibration; _ } ->
      let line i (times, hits) =
        if times = 0
        then None
        else
          Some
            (sprintf
               "  said %2d-%3d%%: right %5.1f%% of %d times"
               (i * 10)
               ((i * 10) + 10)
               (100. *. Float.of_int hits /. Float.of_int times)
               times)
      in
      match kind with
      | Noise -> []
      | Hand_only | Card_counter ->
        sprintf "%s calibration:" (Bot.Kind.name kind)
        :: List.filter_opt (Array.to_list (Array.mapi calibration ~f:line)))
  in
  String.concat ~sep:"\n" (header @ rows @ calibration)
;;
