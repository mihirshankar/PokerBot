(** [Equity] performs exact equity calculation by exhaustive enumeration. *)

open Card
open Deck
open Hand

val equity_exact : card * card -> card * card -> deck -> (float * float) * float
(** [equity_exact h1 h2 deck] computes the exact win probabilities of [h1] vs
    [h2] by evaluating every possible 5-card board from [deck].

    - Returns: ((hero_win, villain_win), tie)
    - [h1] and [h2] are hole-card pairs (2 cards each)
    - [deck] must not contain any of the hole cards *)
