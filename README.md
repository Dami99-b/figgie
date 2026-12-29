# figgie

[![CI](https://github.com/Dami99-b/figgie/actions/workflows/ci.yml/badge.svg)](https://github.com/Dami99-b/figgie/actions/workflows/ci.yml)

[Figgie](https://figgie.com) is a card game Jane Street invented to teach trading. This is
an unofficial implementation in OCaml: the rules engine, bots that price cards with
probability, and a server so you can trade against them in your terminal.

## Play

You need OCaml 5.1 or newer and opam.

```sh
opam install . --deps-only
dune exec figgie -- play
```

| you type  | it means                        |
| --------- | ------------------------------- |
| `b s 5`   | bid $5 for a spade              |
| `o h 9`   | offer one of your hearts at $9  |
| `buy c`   | take the club offer on screen   |
| `sell d`  | sell into the diamond bid       |

To play with other people, one machine runs
`dune exec figgie -- serve -humans 3 -public`, then each of the three players (the host too,
in a second terminal) runs `dune exec figgie -- join -host HOST_IP -name ada`. A bot takes
the fourth seat.

## The game in five lines

- 40 cards: one suit has 12, one has 8, two have 10. Nobody is told which.
- Only the **goal suit** is worth anything: the other suit of the 12-card suit's colour.
- Four or five players put $200 into a pot between them. After four minutes each goal card
  pays $10, and whoever holds the most takes the rest.
- Anyone may bid, offer, buy or sell at any moment, one card at a time.
- Every trade wipes every quote in every suit.

## How the card counter thinks

1. **Which deck is this?** Only 12 are possible. A given hand is likelier from some than
   from others, so Bayes' rule gives each a probability ([belief.ml](lib/belief.ml)).
2. **Count cards.** Every trade is announced. Someone who has sold two more hearts than
   they bought was dealt at least two
   ([card_counter.ml](lib/card_counter.ml)). For each of the 12 decks, a small dynamic
   program counts exactly how many deals give every player at least what they have shown.
3. **Price a card.** A goal card is worth $10, plus how much it improves your share of the
   majority bonus, computed over every way the other goal cards could be spread
   ([valuation.ml](lib/valuation.ml)).
4. **Trade.** Buy below that price and sell above it, keeping $1 of margin.

## Results

10,000 rounds at each of three tables, seats shuffled every round. **Money** is the average
profit per round with a 95% interval. **Error** is the Brier score of each bot's final guess
at the goal suit: 0 is perfect, 0.75 is what you get by always saying 25% each.

| table                     | bot          |  money ($)    | error |
| ------------------------- | ------------ | ------------: | ----: |
| vs 1 hand-only, 2 noise   | card-counter | +59.59 ± 1.18 | 0.658 |
|                           | hand-only    | +58.97 ± 1.16 | 0.713 |
|                           | noise        | -59.28 ± 0.66 |     - |
| 1 counter vs 3 hand-only  | card-counter |  +0.71 ± 1.07 | 0.729 |
|                           | hand-only    |  -0.24 ± 0.36 | 0.708 |
| 3 counters vs 1 hand-only | card-counter |  +0.18 ± 0.34 | 0.729 |
|                           | hand-only    |  -0.55 ± 1.02 | 0.709 |

`noise` trades at random, `hand-only` prices cards from its own hand and never updates,
`card-counter` also counts. Run it yourself with `dune exec figgie -- sim -rounds 10000`,
which also prints how often each stated probability came true.

What this says:

- **Most of the money comes from pricing cards at all.** Either probability bot takes about
  $59 a round from random traders.
- **Counting earns very little extra.** At 10,000 rounds the counter's lead is inside the
  margin of error at every table. So one counter then played three hand-only bots for
  100,000 new rounds (`-rounds 50000` with seeds 3 and 4) and made $0.41 ± 0.33 a round:
  small, but probably real.
- **Against random traders, counting does improve the guess.** Error drops from 0.713 to
  0.658, and when the counter says 60-70% it is right 63.3% of the time.
- **Against bots that sell on purpose, it gets overconfident.** When it says 60-70% it is
  right only 51-52% of the time, and its error is slightly worse than not counting. A player
  chooses which card to sell, and that choice carries information this bot ignores.

## What is approximate

- The counter uses *what* a sale proves, not *why* it happened. People choose what to sell,
  and that choice says something about their hand which the bot ignores.
- The majority-bonus odds assume the goal cards you can't see are spread at random, but
  traders try to collect them.
- Bots learn from trades only, not from what other players bid or offer.
- A new quote must beat the best one, and a quote that crosses trades at the resting
  price. The published rules don't spell these two points out.

## Layout

| folder  | what is in it                                                 |
| ------- | ------------------------------------------------------------- |
| `lib/`  | rules, probabilities, bots and simulation, with no I/O        |
| `net/`  | Async RPC server and terminal client                          |
| `bin/`  | the command line                                              |
| `test/` | expect tests, a brute-force check of the maths, random games  |

## License

[MIT](LICENSE)
