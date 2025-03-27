open Card

type hand = card list
(** An alias for a hand, which represents the set of 5 cards made from the 2
    hole cards the player possesses and the 3 cards from the board that make the
    best ranking hand for the player *)

val create_hand : card list -> hand
(** [create_hand cards] creates a hand from a list of cards *)

val hand_strength : hand -> int
(** [hand_strength hand] returns the strength of the hand as an integer. A
    higher value indicates a stronger hand *)

val compare_hands : hand -> hand -> int
(** [compare_hands hand1 hand2] compares two hands by their hand strength *)

val to_string : hand -> string
(** [to_string hand] returns a string representation of a hand *)
