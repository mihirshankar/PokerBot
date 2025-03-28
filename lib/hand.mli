open Card

type handRanking =
  | HighCard
  | OnePair
  | TwoPair
  | ThreeKind
  | Straight
  | Flush
  | FullHouse
  | FourKind
  | StraightFlush
  | RoyalFlush  (** Alias for poker hand rankings *)

type hand = {
  hand : handRanking;
  strength : int list;
}

val hands : string list
(** [hands] is a list of hand names in descending order of poker hand rankings. *)

val get_hand : t -> hand
(** [get_hand hand_eval] returns the type of poker hand from the hand evaluation. *)

val get_strength : t -> int list
(** [get_strength hand_eval] returns the strength list used for comparing hands. *)

val take : int -> 'a list -> 'a list
(** [take n lst] returns the first [n] elements of the list [lst]. 
    Raises an exception if [n] is greater than the list length. *)

val find_pair : int list -> (int * int list) option
(** [find_pair cards] finds the first pair in a list of card values.
    Returns [Some (pair_value, remaining_cards)] if a pair is found,
    or [None] otherwise. *)

val compare : t -> t -> int
(** [compare hand1 hand2] compares two hand evaluations.
    Returns a negative number if [hand1] is weaker, 
    positive if [hand1] is stronger, 
    and 0 if they are equal. *)

val check_high_card : Card.card list -> int list option
(** [check_high_card cards] checks for a high card hand.
    Returns [Some] with a list of card values sorted by strength, 
    or [None] if no valid high card hand. *)

val check_one_pair : Card.card list -> int list option
(** [check_one_pair cards] checks for a one pair hand.
    Returns [Some] with pair value and remaining card values, 
    or [None] if no pair found. *)

val check_two_pair : Card.card list -> int list option
(** [check_two_pair cards] checks for a two pair hand.
    Returns [Some] with pair values and remaining card value, 
    or [None] if fewer than two pairs found. *)

val check_three_kind : Card.card list -> int list option
(** [check_three_kind cards] checks for a three of a kind hand.
    Returns [Some] with three of a kind value and remaining card values, 
    or [None] if no three of a kind found. *)

val check_straight : Card.card list -> int list option
(** [check_straight cards] checks for a straight hand.
    Returns [Some] with straight values in descending order, 
    or [None] if no straight found. *)

val check_flush : Card.card list -> int list option
(** [check_flush cards] checks for a flush hand.
    Returns [Some] with flush card values in descending order, 
    or [None] if no flush found. *)

val check_full_house : Card.card list -> int list option
(** [check_full_house cards] checks for a full house hand.
    Returns [Some] with three of a kind and pair values, 
    or [None] if no full house found. *)

val check_four_kind : Card.card list -> int list option
(** [check_four_kind cards] checks for a four of a kind hand.
    Returns [Some] with four of a kind value and remaining card value, 
    or [None] if no four of a kind found. *)

val check_straight_flush : Card.card list -> int list option
(** [check_straight_flush cards] checks for a straight flush hand.
    Returns [Some] with straight flush values in descending order, 
    or [None] if no straight flush found. *)

val check_royal_flush : Card.card list -> int list option
(** [check_royal_flush cards] checks for a royal flush hand.
    Returns [Some] with royal flush values if found, 
    or [None] if no royal flush found. *)

val calculate_hand : Card.card list -> Card.card list -> int * int list
(** [calculate_hand community_cards player_cards] evaluates the best possible 
    hand from the given community and player cards.
    Returns a tuple of hand ranking and strength values. *)
