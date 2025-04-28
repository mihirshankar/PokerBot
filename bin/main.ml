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

let rec continue_loop game =
  Printf.printf "\nWould you like to continue the game? Enter(Y/N): ";
  let input = read_line () in
  if input <> "Y" && input <> "N" then (
    Printf.printf "Invalid Input. Please enter: Y/N. (Capital Y or N). ";
    continue_loop game);

  let cond =
    match input with
    | "N" -> false
    | "Y" -> true
    | _ -> failwith "Not a valid reason."
  in
  if not cond then exit 0
  else if game.bankroll_player <= 0. then (
    Printf.printf "You have lost the game. Thank you for playing poker.\n";
    exit 0)
  else if game.bankroll_bot <= 0. then (
    Printf.printf "A player has lost. Thank you for playing poker.\n";
    exit 0)
  else Unix.sleep 1;
  let player_stack = 100. *. game.big_blind_amount in
  let bot_stack = player_stack in
  let game_temp =
    Nlh.GameState.update_player_bankroll
      (Nlh.GameState.update_player_bankroll game false (-1. *. player_stack))
      true (-1. *. bot_stack)
  in
  let bot_stack =
    if game_temp.player_first then bot_stack -. game_temp.big_blind_amount
    else bot_stack -. game_temp.small_blind_amount
  in
  let player_stack =
    if game_temp.player_first then player_stack -. game_temp.small_blind_amount
    else player_stack -. game_temp.big_blind_amount
  in
  let updated_game =
    Nlh.GameState.update_pot game_temp
      (game.small_blind_amount +. game.big_blind_amount)
  in
  let deck = Nlh.Deck.shuffle (Nlh.Deck.create ()) in
  let update1 = Nlh.Deck.draw deck 2 in
  let update2 = Nlh.Deck.draw (snd update1) 2 in
  let player_cards = fst update1 in
  let bot_cards = fst update2 in
  let deck = snd update2 in
  (* let new_round = playround deck in *)
  Printf.printf "\nYour current bankroll is: %f. \n"
    updated_game.bankroll_player;
  Printf.printf "\nYour current stack is: %f. \n" player_stack;
  let string_list = List.map (fun x -> Nlh.Card.to_string x) player_cards in
  let joined = String.concat " | " string_list in
  Printf.printf "You're cards are: %s \n" joined;
  Printf.printf "The pot is: %f \n" updated_game.pot_size;
  let get_user_input () =
    Printf.printf "Do you want to go All-in or Fold? (Enter: 'all' or 'fold')\n";
    let action = read_line () |> String.lowercase_ascii in
    match action with
    | "all" -> true
    | "fold" -> false
    | _ -> failwith "Invalid action. Please type 'all' or 'fold'. \n"
  in
  let d1 =
    if game.player_first then get_user_input ()
    else Nlh.Solver.output_decision game bot_cards
  in
  (match d1 with
  | true -> Printf.printf "Player 1 decided to go all-in. \n"
  | false -> Printf.printf "Player 1 decided to fold. \n");
  if not d1 then
    if updated_game.player_first then
      let bot_stack = bot_stack +. updated_game.pot_size in
      let prefinal_state = Nlh.GameState.update_pot updated_game 0. in
      let final_state =
        Nlh.GameState.update_player_bankroll
          (Nlh.GameState.update_player_bankroll prefinal_state false
             player_stack)
          true bot_stack
      in
      let final_state = update_player final_state in
      continue_loop final_state
    else
      let player_stack = player_stack +. updated_game.pot_size in
      let prefinal_state = Nlh.GameState.update_pot updated_game 0. in
      let final_state =
        Nlh.GameState.update_player_bankroll
          (Nlh.GameState.update_player_bankroll prefinal_state false
             player_stack)
          true bot_stack
      in
      let final_state = update_player final_state in
      continue_loop final_state
  else
    let updated_game =
      if updated_game.player_first then
        Nlh.GameState.update_pot updated_game
          (updated_game.pot_size +. player_stack)
      else
        Nlh.GameState.update_pot updated_game
          (updated_game.pot_size +. bot_stack)
    in
    let player_stack = if updated_game.player_first then 0. else player_stack in
    let bot_stack = if updated_game.player_first then bot_stack else 0. in
    let d2 =
      if updated_game.player_first then
        Nlh.Solver.output_decision updated_game bot_cards
      else get_user_input ()
    in
    (match d2 with
    | true -> Printf.printf "Player 2 decided to go all-in! \n"
    | false -> Printf.printf "Player 2 decided to fold. \n");
    if not d2 then
      if updated_game.player_first then
        let player_stack = player_stack +. updated_game.pot_size in
        let prefinal_state = Nlh.GameState.update_pot updated_game 0. in
        let final_state =
          Nlh.GameState.update_player_bankroll
            (Nlh.GameState.update_player_bankroll prefinal_state false
               player_stack)
            true bot_stack
        in
        let final_state = update_player final_state in
        continue_loop final_state
      else
        let bot_stack = bot_stack +. updated_game.pot_size in
        let prefinal_state = Nlh.GameState.update_pot updated_game 0. in
        let final_state =
          Nlh.GameState.update_player_bankroll
            (Nlh.GameState.update_player_bankroll prefinal_state false
               player_stack)
            true bot_stack
        in
        let final_state = update_player final_state in
        continue_loop final_state
    else
      let updated_game =
        Nlh.GameState.update_pot updated_game
          (updated_game.pot_size +. bot_stack +. player_stack)
      in
      let player_stack = 0. in
      let bot_stack = 0. in

      Printf.printf
        "Both players have gone all-in. We will now show the next bot cards: \n\
         . \n\
        \          The pot is now: %f\n"
        updated_game.pot_size;

      let string_list = List.map (fun x -> Nlh.Card.to_string x) bot_cards in
      let joined = String.concat " | " string_list in
      Printf.printf "The Bot cards are: %s \n" joined;
      Unix.sleep 1;

      let board_cards = Nlh.Deck.draw deck 5 in
      let string_list =
        List.map (fun x -> Nlh.Card.to_string x) (fst board_cards)
      in
      let joined = String.concat " | " string_list in
      Printf.printf "\nWe will now show the table cards: %s \n" joined;

      let bot_hand = Nlh.Hand.calculate_hand (fst board_cards) bot_cards in
      let bot_hand =
        {
          hand = Nlh.Hand.get_hand_ranking (fst bot_hand);
          strength = snd bot_hand;
        }
      in

      let player_hand =
        Nlh.Hand.calculate_hand (fst board_cards) player_cards
      in
      let player_hand =
        {
          hand = Nlh.Hand.get_hand_ranking (fst player_hand);
          strength = snd player_hand;
        }
      in
      (*So what is happening is tha the stack becomes 0 which is good. But then
        there is some money in the bankroll so the code does not fail. However,
        there is nothing in the stack so the player cannot afford the next round
        but it continues anyways.*)
      let compare = Nlh.Hand.compare_hands bot_hand player_hand in
      if compare > 0 then begin
        Printf.printf "The Bot won the round\n";
        let bot_stack =
          bot_stack +. updated_game.pot_size +. game.bankroll_bot
        in
        let pre_final = Nlh.GameState.update_pot updated_game 0. in
        let final_state =
          Nlh.GameState.update_player_bankroll
            (Nlh.GameState.update_player_bankroll pre_final false
               (player_stack +. game.bankroll_player))
            true bot_stack
        in
        let final_state = update_player final_state in
        continue_loop final_state
      end
      else begin
        Printf.printf "You won the round\n";
        let player_stack =
          bot_stack +. updated_game.pot_size +. game.bankroll_player
        in
        let pre_final = Nlh.GameState.update_pot updated_game 0. in
        let final_state =
          (*WAIT IDK IF FALSE means player or bot*)
          Nlh.GameState.update_player_bankroll
            (Nlh.GameState.update_player_bankroll pre_final false
               (player_stack +. game.bankroll_player))
            true bot_stack
        in
        let final_state = update_player final_state in
        continue_loop final_state
      end

let rec main_loop () =
  Printf.printf "Welcome to the poker game:\n\nPlease enter your name: ";

  let player = read_line () in

  Printf.printf
    "\n\
     In this version you can only go all-in or fold.\n\
    \     \n\
     Bankroll is the total amount of money you have. \n\n\
     You need to decide your bankroll. Please enter a number from 50,000 - \
     300,000: ";

  let rec decide_bankroll () =
    try
      let user_input = float_of_string (read_line ()) in
      if user_input >= 50000. && user_input <= 300000. then user_input
      else (
        Printf.printf
          "Please enter a bankroll number between 50,000 - 300,000. \n";
        decide_bankroll ())
    with Failure _ ->
      Printf.printf
        "Value is not a number. (Do not add any commas) Please enter a value \
         again: ";
      decide_bankroll ()
  in

  let user_bankroll = decide_bankroll () in

  Printf.printf
    "Your bankroll is: %f. The all-in amount is 100 * big blind. \n\
    \    Enter an amount to decide the small blind. \n\
    \    Between 1 and %f. (This is big blind / 2): "
    user_bankroll (user_bankroll /. 200.);

  let small_blind =
    let rec decide_small_blind () =
      try
        let user_input = float_of_string (read_line ()) in
        if user_input > 0. && user_input <= user_bankroll /. 2. then user_input
        else (
          Printf.printf "Please enter a Small Blind amount between 1  - %f. \n"
            user_bankroll;
          decide_small_blind ())
      with Failure _ ->
        Printf.printf
          "Value is not a number. (Do not add any commas) Please enter a value \
           again: ";
        decide_small_blind ()
    in
    decide_small_blind ()
  in

  Printf.printf "Your small blind bet is: %f. \nThe Big Blind is: %f. "
    small_blind (small_blind *. 2.0);

  let game = Nlh.GameState.create player user_bankroll small_blind in
  Printf.printf
    "\n\n\nAlright %s! Let's start the game! \n\nShuffling deck!\n\n"
    game.player;

  Unix.sleep 1;
  continue_loop game

let () =
  Random.self_init ();
  main_loop ()
