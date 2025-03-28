val output_decision : GameState.state -> Card.card * Card.card -> bool
(** [output_decision state (c1, c2)] is a boolean decision state representing
    the decision of the solver. [true] represents an all-in, and [false]
    represents a fold. Requires: [state] is a valid game stat of type
    GameState.state and [(c1, c2)] is a ordered pair with two unequal Card.card.*)
