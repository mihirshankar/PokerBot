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

type t = {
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

(* Create a new game state with two players name of player, name of player,
   bankroll_1, bankroll_2, small_blind amount*)
val create : string -> string -> float -> float -> float -> t

(* Update the pot size *)
val update_pot : t -> float -> t

(*Progresses game*)
val new_round : t -> t

(* Update a specific player's bankroll *)
val update_player_bankroll : t -> string -> float -> t

(* Get a player's current bankroll *)
val get_player_bankroll : t -> string -> float
