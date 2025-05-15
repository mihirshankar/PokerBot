(** [Equilibrium] defines a canonical set of preflop hand classes for range
    analysis, and supports generation of dummy Nash-like shove/call ranges. *)

open Card

(** Type of starting hand class: a pocket pair, suited combo, or offsuit combo.
*)
type hand_class =
  | Pair of rank
  | Suited of rank * rank  (** r1 > r2 *)
  | Offs of rank * rank  (** r1 > r2 *)

val classes : hand_class list
(** Canonical list of all 169 preflop hand classes in 13×13 grid order. *)

val label_of_class : hand_class -> string
(** Convert a hand_class to its string label, e.g. ["AKs"], ["QQ"], ["T8o"]. *)

val rep_hole_of_class : hand_class -> card * card
(** Fixed hole-card representatives for each class, e.g. [(As, Ah)], [(Qs, Qc)].
*)

val labels : string array
(** Array of string labels for the 169 hand classes. Indexed to match [classes].
*)

val index_of_class : hand_class -> int
(** Index lookup for a given hand class in the canonical 13×13 ordering. *)

val generate_stub_ranges : unit -> float array * float array
(** [generate_stub_ranges ()] returns a pair of arrays representing simulated
    frequencies for pushing (OOP) and calling (IP) for all 169 preflop hand
    classes. Each float is between [0.0] and [1.0]. *)
