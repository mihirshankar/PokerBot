(* let flop_cards = ref [||] let turn = ref "" let river = ref "" let hole_cards
   = ref "" let ranges = ref "a" *)

(* open NLH.Card open NLH.Deck open NLH.GameState open NLH.Hand open
   NLH.Solver *)

let total_bankroll = 1000

let calc_buy_in big_blind =
  let buy_in = 100 * big_blind in
  let num_buy_ins = total_bankroll / buy_in in
  Printf.printf "Buy-in (100 BB): %d\n" buy_in;
  Printf.printf "You can afford %d full buy-ins.\n" num_buy_ins;
  buy_in

let rec continue_loop total_bankroll =
  if total_bankroll <= 0 then (
    Printf.printf "You have lost the game. Thank you for playing poker.\n";
    exit 0)
  else (
    Printf.printf "\nYour current bankroll is: %d\n" total_bankroll;
    Printf.printf "Do you want to Raise or Fold? (Enter: 'raise' or 'fold')\n";
    let action = read_line () |> String.lowercase_ascii in
    match action with
    | "raise" ->
        let new_total = total_bankroll - 100 in
        (* simulate betting 100 *)
        Printf.printf "You raised! 100 deducted from bankroll.\n";
        continue_loop new_total
    | "fold" ->
        Printf.printf "You folded. Round over. No change to bankroll.\n";
        continue_loop total_bankroll
    | _ ->
        Printf.printf "Invalid action. Please type 'raise' or 'fold'.\n";
        continue_loop total_bankroll)

let rec main_loop () =
  Printf.printf
    "Welcome to the poker game:\n\n\
     You start with %d amount of money.\n\
     Enter an amount to decide the big blind, or type Exit to exit:\n"
    total_bankroll;

  let input = read_line () in
  match String.lowercase_ascii input with
  | "exit" ->
      Printf.printf "Thank you for playing poker.";
      exit 0
  | _ -> (
      try
        let big_blind = int_of_string input in

        let buy_in = calc_buy_in big_blind in
        continue_loop total_bankroll
      with Failure _ ->
        Printf.printf "Invalid input. Try again.\n";
        main_loop ())

let () =
  Random.self_init ();
  main_loop ()
