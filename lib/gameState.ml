type state = {
  player : string;
  bankroll_player : float;
  bankroll_bot : float;
  pot_size : float;
  small_blind_amount : float;
  big_blind_amount : float;
  player_first : bool;
}
(* AF: A value [s] of type [state] represents the current configuration of a
   heads-up poker game. The field [s.player] stores the name of the human
   player. The field [s.bankroll_player] is the number of chips the player
   currently holds. The field [s.bankroll_bot] is the number of chips the bot
   currently holds. The field [s.pot_size] is the total amount of chips in the
   pot at this stage of the hand. The fields [s.small_blind_amount] and
   [s.big_blind_amount] define the blind structure for the round. The field
   [s.player_first] indicates whether the human player acts first this round
   (true) or the bot does (false). This record captures both the economic state
   and positional control of the hand in progress.

   RI: For any valid [state] s, the player name must be a non-empty string. The
   bankrolls for both the player and the bot must be greater than or equal to
   zero. The pot size must also be non-negative. The small blind amount must be
   strictly greater than zero, and the big blind must be strictly greater than
   the small blind. The value of [s.player_first] must indicate a valid boolean,
   which is guaranteed by the type system. These invariants ensure the state
   represents a legal, playable game configuration. *)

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
