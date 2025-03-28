(* let flop_cards = ref [||] let turn = ref "" let river = ref "" let hole_cards
   = ref "" let ranges = ref "a" *)

open Nlh.Card
open Nlh.Deck
open Nlh.GameState
open Nlh.Hand
open Nlh.Solver

(* ====== EXISTING LOGIC, FIXED ====== *)

let calc_buy_in total_bankroll big_blind =
  let buy_in = 100 * big_blind in
  let num_buy_ins = total_bankroll / buy_in in
  Printf.printf "Buy-in (100 BB): %d\n" buy_in;
  Printf.printf "You can afford %d full buy-ins.\n" num_buy_ins;
  buy_in

let rec continue_loop game =
  let total_bankroll = game.bankroll_p2 in
  if total_bankroll <= 0. then (
    Printf.printf "You have lost the game. Thank you for playing poker.\n";
    exit 0)
  else (
    Printf.printf "\nYour current bankroll is: %f\n" total_bankroll;
    Printf.printf "Do you want to Raise or Fold? (Enter: 'raise' or 'fold')\n";
    let action = read_line () |> String.lowercase_ascii in
    match action with
    | "raise" ->
        let updated_game =
          update_player_bankroll game game.player2 (total_bankroll -. 100.0)
        in
        Printf.printf "You raised! 100 deducted from bankroll.\n";
        continue_loop updated_game
    | "fold" ->
        Printf.printf "You folded. Round over. No change to bankroll.\n";
        continue_loop game
    | _ ->
        Printf.printf "Invalid action. Please type 'raise' or 'fold'.\n";
        continue_loop game)

let rec main_loop () =
  Printf.printf "Welcome to the poker game:\n\nPlease enter your name: ";
  let player2 = read_line () in

  Printf.printf
    "You need to decide your bankroll. Please enter a number from 100 - \
     100,000: \n";
  let user_bankroll = float_of_string (read_line ()) in

  Printf.printf
    "Your bankroll is:  %f. Enter an amount to decide the small blind, or type"
    user_bankroll;
  let input = read_line () |> String.lowercase_ascii in
  try
    let small_blind = float_of_string input in
    let player1 = "Bot" in
    let game = create player1 player2 user_bankroll user_bankroll small_blind in
    continue_loop game
  with Failure _ ->
    Printf.printf "Invalid input. Try again.\n";
    main_loop ()

let () =
  Random.self_init ();
  main_loop ()
