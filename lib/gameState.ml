let create player1 player2 small_blind bankroll = {
  player1 = player1
  player2 = player2
  bankroll_p1 = bankroll
  bankroll_p2 = bankroll
  pot_size = bankroll / 10
  small_blind_amount = small_blind
  big_blind_amount = 2 * small_blind
  small_blind_player = player1
  big_blind_player = player2
}

let update_player gameState =
  let temp = gameState.small_blind_player in 
  {gameState with 
  small_blind_player = gameState.big_blind_player;
  big_blind_player = temp}

let update_pot gameState new_pot =
{ gameState with pot_size = new_pot }

let new_round gameState = 
  let gameState = update_player gameState in
  update_pot gameState 0.0

let update_player_bankroll gameState player_name new_bankroll = 
  match player_name with
  | name when name = gameState.player1 -> 
      { gameState with bankroll_p1 = new_bankroll }
  | name when name = gameState.player2 -> 
      { gameState with bankroll_p2 = new_bankroll }
  | _ -> failwith "Player Not Found"


let get_player_bankroll gameState player_name = 
  match player_name with
  | name when name = gameState.player1 -> gameState.bankroll_p1;
  | name when name = gameState.player2 -> gameState.bankroll_p2;
  | _ -> failwith "Player Not Found"