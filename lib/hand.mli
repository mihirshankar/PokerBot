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
(** [check_high_card cards] checks for a high card hand. Returns [Some] with a
    list of card values sorted by strength, or [None] if no valid high card
    hand. *)

(** All other hand checking algorithms are defined similarly according to their
    name. *)

val calculate_hand : Card.card list -> Card.card list -> int * int list
(** [calculate_hand board hole] evaluates the best possible hand from the given
    [board] and [hole] cards. Returns a tuple containing the hand ranking and
    strength values. *)
