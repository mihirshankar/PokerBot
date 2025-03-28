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
(** Alias for a classified poker hand with a given strength *)

val get_hand : hand -> handRanking
(** [get_hand h] returns the hand classification of [h] *)

val get_strength : hand -> int list
(** [get_strength h] returns the strength ranks of [h] *)

val compare : hand -> hand -> int
(** [compare h1 h2] compares two hands by their strength value *)

val check_high_card : Card.card list -> int list option
(** [check_high_card total] returns the ranks of the high cards if present, or
    [None] otherwise *)

val check_one_pair : Card.card list -> int list option
(** [check_one_pair total] returns the ranks of a one pair hand if present, or
    [None] otherwise *)

val check_two_pair : Card.card list -> int list option
(** [check_two_pair total] returns the ranks of a two pair hand if present, or
    [None] otherwise *)

val check_three_kind : Card.card list -> int list option
(** [check_three_kind total] returns the ranks of a three-of-a-kind hand if
    present, or [None] otherwise *)

val check_straight : Card.card list -> int list option
(** [check_straight total] returns the ranks of a straight hand if present, or
    [None] otherwise. Ace-low straights are handled as a distinct case *)

val check_flush : Card.card list -> int list option
(** [check_flush total] returns the ranks of a flush hand if present, or [None]
    otherwise *)

val check_full_house : Card.card list -> int list option
(** [check_full_house total] returns the ranks of a full house hand if present,
    or [None] otherwise *)

val check_four_kind : Card.card list -> int list option
(** [check_four_kind total] returns the ranks of a four-of-a-kind hand if
    present, or [None] otherwise *)

val check_straight_flush : Card.card list -> int list option
(** [check_straight_flush total] returns the ranks of a straight flush hand if
    present, or [None] otherwise *)

val check_royal_flush : Card.card list -> int list option
(** [check_royal_flush total] returns the ranks of a royal flush hand if
    present, or [None] otherwise *)

val calculate_hand : Card.card list -> Card.card list -> int * int list
(** [calculate_hand board hole] returns the classification and ranks of the best
    hand formed from [board], the five community cards, and [hole], the two
    cards dealt to the player *)
