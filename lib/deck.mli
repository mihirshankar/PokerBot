type deck = Card.card list
(** Alias for a deck of cards *)

val create : unit -> deck
(** [create ()] initializes a standard 52-card deck in order *)

val shuffle : deck -> deck
(** [shuffle deck] randomizes the order of the cards in [deck] and returns the
    shuffled deck *)

val draw : deck -> int -> Card.card list * deck
(** [draw deck n] removes [n] cards from the top of [deck] and returns them
    along with the updated deck. If [n] exceeds the number of cards in [deck],
    all remaining cards are drawn and the rest is empty. *)

val card_count : deck -> int
(** [card_count deck] returns the number of cards remaining in [deck] *)

val is_empty : deck -> bool
(** [is_empty deck] returns [true] if [deck] has no cards, [false] otherwise *)
