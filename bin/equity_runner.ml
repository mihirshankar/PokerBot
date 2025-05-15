(* bin/equity_runner.ml *)

open Nlh.Card
open Nlh.Deck
open Nlh.Equity

let run_case (label, (h1a, h1b), (h2a, h2b)) =
  let deck0 = create () in
  let deck =
    List.filter (fun c -> c <> h1a && c <> h1b && c <> h2a && c <> h2b) deck0
  in
  let eq = equity_exact (h1a, h1b) (h2a, h2b) deck in
  Printf.printf "%s: Equity of %s %s vs %s %s = %.4f\n%!" label (to_string h1a)
    (to_string h1b) (to_string h2a) (to_string h2b) eq

let () =
  let cases =
    [
      ( "AA vs JJ",
        ((Ace, Spades), (Ace, Hearts)),
        ((Jack, Spades), (Jack, Hearts)) );
      ( "AKs vs QJs",
        ((Ace, Hearts), (King, Hearts)),
        ((Queen, Spades), (Jack, Spades)) );
      ( "TT vs 99",
        ((Ten, Clubs), (Ten, Diamonds)),
        ((Nine, Clubs), (Nine, Diamonds)) );
    ]
  in
  List.iter run_case cases
