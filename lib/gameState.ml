type state = {
  player : string;
  bankroll_player : float;
  bankroll_bot : float;
  pot_size : float;
  small_blind_amount : float;
  big_blind_amount : float;
  player_first : bool;
}

let create player bankroll small_blind =
  {
    player;
    bankroll_player = bankroll;
    bankroll_bot = bankroll;
    pot_size = 0.0;
    small_blind_amount = small_blind;
    big_blind_amount = 2.0 *. small_blind;
    player_first = true;
  }

let update_player gameState =
  { gameState with player_first = not gameState.player_first }

let update_pot gameState new_pot = { gameState with pot_size = new_pot }

let update_player_bankroll gameState bot_cond to_add =
  match bot_cond with
  | true -> { gameState with bankroll_bot = gameState.bankroll_bot +. to_add }
  | false ->
      { gameState with bankroll_player = gameState.bankroll_player +. to_add }
