let create () = {
  player1 = string;
  player2: string;
  bankroll_p1: float;
  bankroll_p2: float;
  pot_size = 0 ;
  small_blind_amount: float;
  big_blind_amount = small_blind_amount * 2;
  small_blind_player: string;  (* name of small blind player *)
  big_blind_player: string;

}

let update_player gameState =
  let temp = gameState.small_blind_player in 
  {gameState with 
  small_blind_player = gameState.big_blind_player;
  big_blind_player = temp}

let update_pot gameState new_pot =
{ gameState with pot_size = new_pot }

let new_round () {

}

let update_player_bankroll gameState player_name = 


let get_player_bankroll gameState player_name = 
  match player_name with
  | name when name = gameState.player1 -> gameState.bankroll_p1;
  | name when name = gameState.player2 -> gameState.bankroll_p2;
  | _ -> failwith "Player Not Found"