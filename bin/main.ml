(* let flop_cards = ref [||] let turn = ref "" let river = ref "" let hole_cards
   = ref "" let ranges = ref "a" *)

open Nlh.Card
open Nlh.Deck
open Nlh.GameState
open Nlh.Hand
open Nlh.Solver

let calc_buy_in total_bankroll big_blind =
  let buy_in = 100 * big_blind in
  let num_buy_ins = total_bankroll / buy_in in
  Printf.printf "Buy-in (100 BB): %d\n" buy_in;
  Printf.printf "You can afford %d full buy-ins.\n" num_buy_ins;
  buy_in

let playround deck =
  Printf.printf "Dealing Cards...\n";
  let drawn = draw deck 2 in
  let cardlst = fst drawn in
  let string_list = List.map (fun x -> Nlh.Card.to_string x) cardlst in
  let joined = String.concat ", " string_list in
  Printf.printf "You're cards are: %s \n" joined;
  deck

let rec continue_loop game deck =
  let total_bankroll = game.bankroll_p2 in
  if total_bankroll <= 0. then (
    Printf.printf "You have lost the game. Thank you for playing poker.\n";
    exit 0)
  else
    let deck = shuffle deck in
    let new_round = playround deck in
    Printf.printf "\nYour current bankroll is: %f. \n" total_bankroll;
    Printf.printf "Do you want to go All-in or Fold? (Enter: 'all' or 'fold')\n";
    let action = read_line () |> String.lowercase_ascii in
    match action with
    | "raise" ->
        let updated_game =
          update_player_bankroll game game.player2 (total_bankroll -. 100.0)
        in
        Printf.printf "You raised! %f deducted from bankroll. \n" 100.;
        continue_loop updated_game new_round
    | "fold" ->
        Printf.printf "You folded. Round over. No change to bankroll. \n";
        continue_loop game deck
    | _ ->
        Printf.printf "Invalid action. Please type 'all' or 'fold'. \n";
        continue_loop game deck

let rec main_loop () =
  Printf.printf "Welcome to the poker game:\n\nPlease enter your name: ";
  let player2 = read_line () in

  Printf.printf
    "\n\
     In this version you can only go all-in or fold. The all-in amount is $%f.\n\
    \    \n\
     Bankroll is the total amount of money you have. So the number of rounds \
     play (worst case) is \n\
    \    \n\
     Bankroll / 100.\n\
    \    \n\n\
     You need to decide your bankroll. Please enter a number from 100 - \
     100,000: "
    100.;
  let user_bankroll = float_of_string (read_line ()) in

  Printf.printf
    "Your bankroll is:  %f. Enter an amount to decide the small blind: "
    user_bankroll;
  let input = read_line () |> String.lowercase_ascii in
  try
    let small_blind = float_of_string input in
    Printf.printf "Your small blind bet is: %f. \nThe computer will bet: %f. "
      small_blind (small_blind *. 2.0);
    let player1 = "Bot" in
    let game = create player1 player2 user_bankroll small_blind in
    Printf.printf "Alright let's start the game! \nShuffling deck!";
    let deck = Nlh.Deck.create () in
    continue_loop game deck
  with Failure _ ->
    Printf.printf "Invalid input. Try again.\n";
    main_loop ()

let () =
  Random.self_init ();
  main_loop ()
