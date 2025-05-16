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
  | RoyalFlush
      (** [handRanking] enumerates the possible ranked types of poker hands,
          from weakest (HighCard) to strongest (RoyalFlush). *)

type hand = {
  hand : handRanking;
  strength : int list;
}
(** A [hand] record contains the hand's ranking and a list of strength
    tiebreakers (e.g. kicker cards). Used to compare poker hands. *)

val get_hand : hand -> handRanking
(** [get_hand hand_eval] returns the type of poker hand from the hand
    evaluation. *)

val get_strength : hand -> int list
(** [get_strength hand_eval] returns the strength list used for comparing hands.
*)

val get_hand_ranking : int -> handRanking
(** [get_hand_ranking] returns the corresponding hand ranking for an integer
    value, mapping 0-9 to ranks High Card through Royal Flush. *)

val string_of_hand_ranking : handRanking -> string
(** [string_of_hand_ranking] converts a hand ranking into a string. *)

val take : int -> 'a list -> 'a list
(** [take n lst] returns the first [n] elements of the list [lst]. Raises an
    exception if [n] is greater than the list length. *)

val find_pair : int list -> (int * int list) option
(** [find_pair cards] finds the first pair in a list of card values. Returns
    [Some (pair_value, remaining_cards)] if a pair is found, or [None]
    otherwise. *)

val compare_hands : hand -> hand -> int
(** [compare_hands hand1 hand2] compares two hands. Returns a negative number if
    [hand1] is weaker, positive if [hand1] is stronger, and 0 if they are equal.
*)
val check_high_card : Card.card list -> int list option
(** [check_high_card cards] checks if a valid high card hand exists. Returns
    [Some ranks] with the five highest unique ranks if available, or [None] otherwise. *)

val check_one_pair : Card.card list -> int list option
(** [check_one_pair cards] checks for a one-pair hand. Returns [Some] with the
    pair value followed by up to three kickers, or [None] if no pair is found. *)

val check_two_pair : Card.card list -> int list option
(** [check_two_pair cards] checks for two distinct pairs and a kicker. Returns
    [Some ranks] if two pairs are found, or [None] otherwise. *)

val check_three_kind : Card.card list -> int list option
(** [check_three_kind cards] checks for three cards of the same rank. Returns
    [Some ranks] with the triplet followed by up to two kickers, or [None]. *)

val check_straight : Card.card list -> int list option
(** [check_straight cards] checks for a straight. Returns [Some ranks] where the
    head is the high card of the straight, or [None] if no straight exists. *)

val check_flush : Card.card list -> int list option
(** [check_flush cards] checks for five or more cards of the same suit.
    Returns [Some ranks] of the highest flush cards, or [None] if no flush found. *)

val check_full_house : Card.card list -> int list option
(** [check_full_house cards] checks for a full house (three of a kind + pair).
    Returns [Some [triple_rank; pair_rank]] or [None] if not found. *)

val check_four_kind : Card.card list -> int list option
(** [check_four_kind cards] checks for four cards of the same rank.
    Returns [Some [quad_rank; kicker]] or [None] if no four of a kind is present. *)

val check_straight_flush : Card.card list -> int list option
(** [check_straight_flush cards] checks for a straight flush (5 sequential cards
    of the same suit). Returns [Some ranks] if found, or [None] otherwise. *)

val check_royal_flush : Card.card list -> int list option
(** [check_royal_flush cards] checks for a royal flush (A-K-Q-J-T of same suit).
    Returns [Some [14]] (Ace high) if found, or [None]. *)


val calculate_hand : Card.card list -> Card.card list -> int * int list
(** [calculate_hand board hole] evaluates the best possible hand from the given
    [board] and [hole] cards. Returns a tuple containing the hand ranking and
    strength values. *)
