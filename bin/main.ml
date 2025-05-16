open Nlh.Card
open Nlh.Deck
open Nlh.GameState
open Nlh.Hand
open Nlh.Solver
open Nlh.Equity
open Nlh.Equilibrium.Equilibrium

let reset = "\027[0m"
let bold = "\027[1m"
let underline = "\027[4m"
let red = "\027[31m"
let green = "\027[32m"
let yellow = "\027[33m"
let blue = "\027[34m"
let magenta = "\027[35m"
let cyan = "\027[36m"
let white = "\027[37m"
let bg_black = "\027[40m"
let bg_green = "\027[42m"
let bg_blue = "\027[44m"
let bg_red = "\027[41m"
let box_top = "+" ^ String.make 58 '-' ^ "+"
let box_bottom = "+" ^ String.make 58 '-' ^ "+"
let card_top = "+----+"

let card_box = [| "┌─────┐"; "│     │"; "│     │"; "└─────┘" |]

(** [display_equity player_cards bot_cards deck] calculates and displays the
    exact equity percentages for both players and potential ties based on their
    hole cards and the remaining deck. *)
let display_equity (player_cards : card list) (bot_cards : card list)
    (deck : card list) : unit =
  let pair_from_list = function
    | [ c1; c2 ] -> (c1, c2)
    | _ -> invalid_arg "Hole-card list must contain exactly two cards"
  in
  let player_hole = pair_from_list player_cards in
  let bot_hole = pair_from_list bot_cards in

  let reduced_deck =
    List.filter
      (fun c -> not (List.mem c player_cards || List.mem c bot_cards))
      deck
  in

  let eq = equity_exact player_hole bot_hole reduced_deck in

  Printf.printf
    "\nHero equity: %.2f%%   |   Villain equity: %.2f%%   |   Tie: %.2f%%\n"
    (fst (fst eq) *. 100.0)
    (snd (fst eq) *. 100.0)
    (snd eq *. 100.0);
  flush stdout

(** [clear_screen ()] clears the terminal screen by using ANSI escape sequences.
*)
let clear_screen () =
  Printf.printf "\027[2J";
  Printf.printf "\027[H";
  flush stdout

(** [print_at_position x y str] prints the string [str] at the position
    specified by coordinates [x] and [y] on the terminal screen. *)
let print_at_position x y str =
  Printf.printf "\027[%d;%dH%s" y x str;
  flush stdout

(** [deal_single_card x y] displays a card outline at the position specified by
    coordinates [x] and [y] with a small animation delay. *)
let deal_single_card x y =
  Array.iteri (fun i line -> print_at_position x (y + i) line) card_box;
  Unix.sleepf 0.5

(** [deal_multiple_cards num_cards] creates an animation of dealing [num_cards]
    cards across the screen with visual feedback to the user. *)
let deal_multiple_cards num_cards =
  clear_screen ();
  Printf.printf "%s%sDealing cards...%s\n" bold cyan reset;

  for i = 0 to num_cards - 1 do
    deal_single_card (5 + (i * 10)) 5
  done;

  Unix.sleepf 0.5;
  clear_screen ();
  Printf.printf "\n"

(** [calc_buy_in total_bankroll big_blind] calculates the standard buy-in amount
    (100 big blinds) and the number of buy-ins the player can afford with their
    total bankroll. Returns the buy-in amount. *)
let calc_buy_in total_bankroll big_blind =
  let buy_in = 100 * big_blind in
  let num_buy_ins = total_bankroll / buy_in in
  Printf.printf "%sBuy-in (100 BB): %d%s\n" yellow buy_in reset;
  Printf.printf "%sYou can afford %d full buy-ins.%s\n" green num_buy_ins reset;
  buy_in

(** [decide_bankroll ()] asks the user to choose a bankroll between 50,000 and
    300,000. *)
let rec decide_bankroll () =
  try
    let input = float_of_string (read_line ()) in
    if input >= 50000. && input <= 300000. then input
    else (
      Printf.printf
        "%sPlease enter a bankroll number between 50,000 - 300,000.%s: " red
        reset;
      decide_bankroll ())
  with Failure _ ->
    Printf.printf
      "%sValue is not a number. (Do not add any commas) Please enter a value \
       again:%s "
      red reset;
    decide_bankroll ()

(** [get_user_input ()] prompts the user for 'all' or 'fold' and returns a
    boolean. *)
let rec get_user_input () =
  Printf.printf
    "\n%s%sDo you want to go All-in or Fold? (Enter: 'all' or 'fold')%s: " bold
    yellow reset;
  let action = read_line () |> String.lowercase_ascii in
  match action with
  | "all" -> true
  | "fold" -> false
  | _ ->
      Printf.printf "%sInvalid action. Please type 'all' or 'fold'.%s " red
        reset;
      get_user_input ()

(** [decide_small_blind max_bb] asks user to enter a small blind between 1 and
    [max_bb]. *)
let rec decide_small_blind max_bb =
  try
    let input = float_of_string (read_line ()) in
    if input > 0. && input <= max_bb then input
    else (
      Printf.printf "%sPlease enter a Small Blind amount between 1 - %.2f.%s\n"
        red max_bb reset;
      decide_small_blind max_bb)
  with Failure _ ->
    Printf.printf
      "%sValue is not a number. (Do not add any commas) Please enter a value \
       again:%s "
      red reset;
    decide_small_blind max_bb

(** [print_start_screen ()] displays the welcome and game rule screen. *)
let print_start_screen () =
  Printf.printf "%s%s%s\n" bold box_top reset;
  Printf.printf
    "%s%s         WELCOME TO NO LIMIT TEXAS HOLD'EM POKER         %s\n" bg_blue
    white reset;
  Printf.printf "%s%s%s\n\n" bold box_bottom reset;
  Printf.printf "%s%sPlease enter your name:%s " bold cyan reset

(** [continue_loop game] handles the flow of the poker game after each hand,
    asking if the player wants to continue, handling bankroll updates, dealing
    new cards, and processing player actions. Returns a recursive call to itself
    with the updated game state for the next hand. *)
let rec continue_loop game =
  Printf.printf "\n%s%sWould you like to continue the game? Enter(Y/N): %s" bold
    cyan reset;
  let input = read_line () in
  if input <> "Y" && input <> "N" then (
    Printf.printf "%sInvalid Input. Please enter: Y/N. (Capital Y or N).%s " red
      reset;
    continue_loop game);

  let cond =
    match input with
    | "N" -> false
    | "Y" -> true
    | _ -> failwith "Not a valid reason."
  in
  if not cond then (
    Printf.printf
      "%s%sThank you for playing poker.%s\n\
       Your total take away is: %s%s$%.2f%s\n"
      bold red reset bold green game.bankroll_player reset;
    exit 0)
  else if game.bankroll_player <= 0. then (
    Printf.printf "%s%sYou have lost the game. Thank you for playing poker.\n"
      bold red;
    exit 0)
  else if game.bankroll_bot <= 0. then (
    Printf.printf "%s%sA player has lost. Thank you for playing poker.%s\n" bold
      red reset;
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
  deal_multiple_cards 2;
  let update1 = Nlh.Deck.draw deck 2 in
  let update2 = Nlh.Deck.draw (snd update1) 2 in
  let player_cards = fst update1 in
  let bot_cards = fst update2 in
  let deck = snd update2 in

  Printf.printf "\n%s" box_top;
  Printf.printf "\n%sYour current bankroll is: %s%.2f%s" bold green
    updated_game.bankroll_player reset;
  Printf.printf "\n%sYour current stack is: %s%.2f%s\n" bold yellow player_stack
    reset;

  let string_list = List.map (fun x -> Nlh.Card.to_string x) player_cards in
  let joined = String.concat " | " string_list in
  Printf.printf "%s%sYour cards are:%s %s%s%s%s\n" bold cyan reset bg_black
    white joined reset;
  Printf.printf "%sPot size: %s%.2f%s\n" bold green updated_game.pot_size reset;
  Printf.printf "%s%s" box_bottom reset;

  let rec get_user_input () =
    Printf.printf
      "\n%s%sDo you want to go All-in or Fold? (Enter: 'all' or 'fold')%s: "
      bold yellow reset;
    let action = read_line () |> String.lowercase_ascii in
    match action with
    | "all" -> true
    | "fold" -> false
    | _ ->
        Printf.printf "%sInvalid action. Please type 'all' or 'fold'.%s " red
          reset;
        get_user_input ()
  in
  let decision1 =
    if game.player_first then (
      Printf.printf
        "\n\
         %s%sYou are player 1%s %s%sand the%s %s%sBot is player 2%s %s%sfor \
         this round.%s"
        bold cyan reset bold white reset bold magenta reset bold white reset;
      get_user_input ())
    else (
      Printf.printf
        "\n\
         %s%sYou are player 2%s %s%sand the%s %s%sBot is player 1%s %s%sfor \
         this round.%s"
        bold cyan reset bold white reset bold magenta reset bold white reset;
      Nlh.Solver.output_decision game bot_cards)
  in
  (match decision1 with
  | true ->
      Printf.printf "%s%s\nPlayer 1 decided to go all-in!%s\n" bold green reset
  | false -> Printf.printf "%s%s\nPlayer 1 decided to fold.%s\n" bold red reset);
  if not decision1 then
    if updated_game.player_first then
      let bot_stack = bot_stack +. updated_game.pot_size in
      let prefinal_state = Nlh.GameState.update_pot updated_game 0. in
      let final_state =
        Nlh.GameState.update_player_bankroll
          (Nlh.GameState.update_player_bankroll prefinal_state false
             player_stack)
          true bot_stack
      in
      let final_state = Nlh.GameState.update_player final_state in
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
      let final_state = Nlh.GameState.update_player final_state in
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
    let decision2 =
      if updated_game.player_first then
        Nlh.Solver.output_decision updated_game bot_cards
      else get_user_input ()
    in
    (match decision2 with
    | true ->
        Printf.printf "%s%sPlayer 2 decided to go all-in!%s\n" bold green reset
    | false -> Printf.printf "%s%sPlayer 2 decided to fold.%s\n" bold red reset);
    if not decision2 then
      if updated_game.player_first then
        let player_stack = player_stack +. updated_game.pot_size in
        let prefinal_state = Nlh.GameState.update_pot updated_game 0. in
        let final_state =
          Nlh.GameState.update_player_bankroll
            (Nlh.GameState.update_player_bankroll prefinal_state false
               player_stack)
            true bot_stack
        in
        let final_state = Nlh.GameState.update_player final_state in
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
        let final_state = Nlh.GameState.update_player final_state in
        continue_loop final_state
    else
      let updated_game =
        Nlh.GameState.update_pot updated_game
          (updated_game.pot_size +. bot_stack +. player_stack)
      in

      Printf.printf
        "\n\
         %s%s%s\n\
         %sBoth players have gone all-in. We will now reveal all cards:%s\n\
         %sPot size: %.2f%s\n\
         %s%s\n"
        bold box_top reset bold reset green updated_game.pot_size reset
        box_bottom reset;

      Unix.sleep 1;

      let board_cards = Nlh.Deck.draw deck 5 in
      deal_multiple_cards 5;
      let board = fst board_cards in
      let string_list = List.map (fun x -> Nlh.Card.to_string x) board in
      let joined = String.concat " | " string_list in
      Printf.printf "\n%s%sTable cards:%s %s%s%s%s\n" bold cyan reset bg_blue
        white joined reset;

      (* Display equity information using our new function *)
      display_equity player_cards bot_cards deck;

      let bot_hand = Nlh.Hand.calculate_hand board bot_cards in
      let bot_hand =
        {
          hand = Nlh.Hand.get_hand_ranking (fst bot_hand);
          strength = snd bot_hand;
        }
      in

      let player_hand = Nlh.Hand.calculate_hand board player_cards in
      let player_hand =
        {
          hand = Nlh.Hand.get_hand_ranking (fst player_hand);
          strength = snd player_hand;
        }
      in

      let compare = Nlh.Hand.compare_hands bot_hand player_hand in
      if compare > 0 then begin
        let player_string =
          List.map (fun x -> Nlh.Card.to_string x) player_cards
          |> String.concat " | "
        in
        Printf.printf "\n%s%sYour cards:%s %s%s%s%s\n" bold cyan reset bg_black
          white player_string reset;
        let bot_string =
          List.map (fun x -> Nlh.Card.to_string x) bot_cards
          |> String.concat " | "
        in
        Printf.printf "%s%sBot cards:%s %s%s%s%s\n" bold magenta reset bg_black
          white bot_string reset;
        Printf.printf "%s%s%sThe Bot won the round!%s\n" bold bg_red white reset;
        Printf.printf "%sYou lost: %s$%.2f%s" bold green
          (updated_game.pot_size /. 2.)
          reset;
        let delta_bot = updated_game.pot_size in
        let delta_player = 0.0 in

        let cleared = Nlh.GameState.update_pot updated_game 0.0 in
        let interim_state =
          Nlh.GameState.update_player_bankroll cleared false delta_player
        in
        let final_state =
          Nlh.GameState.update_player_bankroll interim_state true delta_bot
        in
        continue_loop (Nlh.GameState.update_player final_state)
      end
      else if compare < 0 then begin
        let player_string =
          List.map (fun x -> Nlh.Card.to_string x) player_cards
          |> String.concat " | "
        in
        Printf.printf "\n%s%sYour cards:%s %s%s%s%s\n" bold cyan reset bg_black
          white player_string reset;
        let bot_string =
          List.map (fun x -> Nlh.Card.to_string x) bot_cards
          |> String.concat " | "
        in
        Printf.printf "%s%sBot cards:%s %s%s%s%s\n" bold magenta reset bg_black
          white bot_string reset;
        Printf.printf "%s%s%sYou won the round!%s\n" bold bg_green white reset;
        Printf.printf "%sYou won: %s$%.2f%s" bold green updated_game.pot_size
          reset;
        let delta_player = updated_game.pot_size in
        (* player gets the pot *)
        let delta_bot = 0.0 in
        (* bot gets nothing *)

        let cleared = Nlh.GameState.update_pot updated_game 0.0 in
        let interim_state =
          Nlh.GameState.update_player_bankroll cleared false delta_player
        in
        let final_state =
          Nlh.GameState.update_player_bankroll interim_state true delta_bot
        in

        continue_loop (Nlh.GameState.update_player final_state)
      end
      else if compare = 0 then begin
        Printf.printf
          "\n%s%sIt's a split pot! (Everybody loves a chop pot!) %s\n" bold cyan
          reset;
        let half_pot = updated_game.pot_size /. 2.0 in
        let remainder = updated_game.pot_size -. (half_pot *. 2.0) in
        let bot_add = half_pot in
        let player_add =
          if remainder > 0.0 then half_pot +. remainder else half_pot
        in
        let cleared = Nlh.GameState.update_pot updated_game 0.0 in
        let final_state =
          Nlh.GameState.update_player_bankroll
            (Nlh.GameState.update_player_bankroll cleared false player_add)
            true bot_add
        in
        continue_loop (Nlh.GameState.update_player final_state)
      end
      else if compare = 0 then begin
        Printf.printf
          "\n%s%sIt's a split pot! (Everybody loves a chop pot!) %s\n" bold cyan
          reset;
        let half_pot = updated_game.pot_size /. 2.0 in
        let remainder = updated_game.pot_size -. (half_pot *. 2.0) in
        let updated_state = Nlh.GameState.update_pot updated_game 0.0 in
        let bot_add = half_pot in
        let player_add =
          if remainder > 0.0 then half_pot +. remainder else half_pot
        in
        let final_state =
          Nlh.GameState.update_player_bankroll
            (Nlh.GameState.update_player_bankroll updated_state false
               (player_add +. game.bankroll_player))
            true
            (bot_add +. game.bankroll_bot)
        in
        let final_state = Nlh.GameState.update_player final_state in
        continue_loop final_state
      end

let rec main_loop () =
  print_start_screen ();
  let player = read_line () in

  Printf.printf
    "\n\
     %s%sGame Rules:%s\n\
     • In this version you can only go all-in or fold.\n\
     • Bankroll is the total amount of money you have.\n\
     • Stack is the amount you bring to the table for each hand.\n\n\
     %s%sYou need to decide your bankroll. Please enter a number from 50,000 - \
     300,000:%s "
    bold yellow reset bold green reset;

  let user_bankroll = decide_bankroll () in

  Printf.printf
    "%sYour bankroll is: %s%.2f%s\n\
     %sThe all-in amount is 100 × big blind.%s\n\
     %sEnter an amount to decide the small blind between 1 and %.2f:%s "
    bold green user_bankroll reset yellow reset bold
    (user_bankroll /. 100. /. 2.)
    reset;

  let small_blind = decide_small_blind (user_bankroll /. 100. /. 2.) in

  Printf.printf
    "%s%sYour small blind bet is: %.2f%s\n%s%sThe Big Blind is: %.2f%s\n" bold
    cyan small_blind reset bold yellow (small_blind *. 2.0) reset;

  let game = Nlh.GameState.create player user_bankroll small_blind in
  Printf.printf
    "\n\n%s%sAlright %s! Let's start the game!%s\n\n%s%sShuffling deck...%s\n\n"
    bold green game.player reset bold cyan reset;

  Unix.sleep 1;
  continue_loop game

let () =
  Random.self_init ();
  Nlh.Solver.init_ranges "data/ip_ranges.json" "data/oop_ranges.json";
  main_loop ()
