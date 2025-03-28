type state = {
  player1 : string;
  player2 : string;
  bankroll_p1 : float;
  bankroll_p2 : float;
  pot_size : float;
  small_blind_amount : float;
  big_blind_amount : float;
  small_blind_player : string;
  big_blind_player : string;
}

val create : string -> string -> float -> float -> state
(**[create player1 player2 small_blind bankroll] creates a new game state from
   the name of each player, the bankroll and the size of the blind*)

val update_pot : state -> float -> state
(**[update_pot] updates the pot size based on the current state of the game and
   the choices of the betters*)

val new_round : state -> state
(**[new_round gameState] progresses the game forward by resetting the pot and
   swapping the blinds*)

val update_player_bankroll : state -> string -> float -> state
(**[update_player_bankroll gameState player_name to_add] updates the bankroll of
   [player_name] by a [to_add] amount*)

val get_player_bankroll : state -> string -> float
(**[get_player_bankroll gameState player_name] returns a [player_name]'s
   bankroll from game state*)
