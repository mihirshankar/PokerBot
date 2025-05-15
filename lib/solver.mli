(** Solver – pre-flop shove / fold logic *)

(** {1 Initialisation} *)

val init_ranges : string -> string -> unit
(** [init_ranges path] loads the JSON frequency table (see README for format).
    Call it once at start-up if you need a custom file; otherwise the solver
    will auto-load ["ranges.json"] the first time it is used. *)

(** {1 Core functionality} *)

val key_of_cards : Card.card list -> string
(** [key_of_cards hole_cards] converts two hole-cards into a canonical
    starting-hand key such as ["AA"], ["AKs"], ["QJo"].

    Requires: [hole_cards] contains exactly two distinct cards. *)

val output_decision : GameState.state -> Card.card list -> bool
(** [output_decision state hole_cards] returns [true] when the solver chooses to
    shove (all-in) and [false] when it folds.

    • If the hand key is not present in the loaded ranges, the default frequency
    is [0.0] (always fold). • [init_ranges] must have been called, either
    explicitly or by the solver’s automatic initialisation. *)
