(** Solver – pre-flop shove / fold logic *)

(** {1 Initialisation} *)

module StringMap : Map.S with type key = string

type range_table = {
  ip : float StringMap.t;
  oop : float StringMap.t;
}
(** Alias for a table of ranges for IP and OOP player *)

val init_ranges : string -> string -> unit
(** [init_ranges path] loads the JSON frequency table (see README for format).
    Call it once at start-up if you need a custom file; otherwise the solver
    will auto-load ["ranges.json"] the first time it is used. *)

val get_ranges : unit -> range_table
(** [get_ranges ()] returns the current IP and OOP range tables. Fails if not
    yet initialized. *)

val ranges_ref : range_table option ref
(** [ranges_ref] holds the currently loaded IP/OOP ranges, or None until
    [init_ranges] is called). *)

(** {1 Core functionality} *)

val key_of_cards : Card.card list -> string
(** [key_of_cards hole_cards] converts two hole-cards into a canonical
    starting-hand key such as ["AA"], ["AKs"], ["QJo"].

    Requires: [hole_cards] contains exactly two distinct cards. *)

val bot_in_position : GameState.state -> bool
(** [bot_in_position st] returns whether the bot is in position in the game
    [st]. *)

val output_decision : GameState.state -> Card.card list -> bool
(** [output_decision state hole_cards] returns [true] if the solver chooses to
    shove (all-in), and [false] if it folds.

    - If the hand key is not found in the range table, the default frequency is
      [0.0].
    - Requires: [init_ranges] must have been called beforehand, either
      explicitly or via automatic initialization on first call. *)
