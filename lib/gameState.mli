type state = {
  player : string;
  bankroll_player : float;
  bankroll_bot : float;
  pot_size : float;
  small_blind_amount : float;
  big_blind_amount : float;
  player_first : bool;
}
(** Abstraction Function: A [state] represents a single round of a poker game
    with pot, blinds, and who plays first. Representation Invariant:
    - pot_size ≥ 0
    - bankroll_player ≥ 0, bankroll_bot ≥ 0
    - small_blind_amount > 0, big_blind_amount = 2 × small_blind_amount *)

val create : string -> float -> float -> state
(**[create user_player bankroll small_blind] creates a new game state from the
   name of each player, the bankroll and the size of the blind*)

val update_player : state -> state
(** [update_player st] toggles the [player_first] field in [st], switching the
    order of play for the next hand. *)

val update_pot : state -> float -> state
(**[update_pot] updates the pot size based on the current state of the game and
   the choices of the betters*)

val update_player_bankroll : state -> bool -> float -> state
(**[update_player_bankroll gameState player_name to_add] updates the bankroll of
   [player_name] by a [to_add] amount*)
