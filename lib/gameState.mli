(**big & small blind*)

(**pot size*)

(*if you big blind have a decision that means that the pot is 
    
    S1: We are big blind, pot is buyin + big blind, amount to call is Buy in -big blind
    S2: We are small blind, pot is small blind + big blind, amount to call is Buy in - small blind

    *)
(*
Contains positions
pot sizes
most recent bet made by each player
*)

type state = {
  player1 : string;
  player2 : string;
  bankroll_p1 : float;
  bankroll_p2 : float;
  pot_size : float;
  small_blind_amount : float;
  big_blind_amount : float;
  small_blind_player : string; (* name of small blind player *)
  big_blind_player : string; (* name of big blind player *)
}
(** Alias for all of the metrics associated with a heads-up poker game *)

val create : string -> string -> float -> float -> state
(** [create player1 player2 small_blind bankroll] creates a new game state with
    [player1] and [player2] as the players, [small_blind] as the small blind
    amount, and both players starting with a bankroll of [bankroll] *)

val update_pot : state -> float -> state
(** [update_pot gameState new_pot] returns a new game state where the pot size
    is updated to [new_pot] *)

val new_round : state -> state
(** [new_round gameState] returns a frseh game state where the small blind and
    big blind players swap and the pot size is reset to 0 *)

val update_player_bankroll : state -> string -> float -> state
(** [update_player_bankroll gameState player_name to_add] returns a new game
    state where the bankroll of player [player_name] is increased by [to_add].
    Raises: [Failure "Player Not Found"] if [player_name] does not match an
    existing player *)

val get_player_bankroll : state -> string -> float
(** [get_player_bankroll gameState player_name] returns the bankroll of the
    player with [player_name] *)
