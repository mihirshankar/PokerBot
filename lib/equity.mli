open Card
open Deck
open Hand

val equity_exact :
  ?trials:int -> card * card -> card * card -> deck -> (float * float) * float
(** [equity_exact h1 h2 deck] computes the exact preflop equity of two players
    holding hands [h1] and [h2] against each other. It simulates all possible
    5-card boards using the remaining [deck] and evaluates each resulting hand.

    Returns a triple [(w1, w2), tie] where:
    - [w1] is the probability that [h1] wins,
    - [w2] is the probability that [h2] wins,
    - [tie] is the probability of a tie.

    All returned values are floats between [0.0] and [1.0], and
    [w1 + w2 + tie = 1.0]. *)
