open Card

type hand =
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

val hands : string list

type t = {
  hand : hand;
  strength : int list;
}

val get_hand : t -> hand
val get_strength : t -> int list
val take : int -> 'a list -> 'a list
val find_pair : int list -> (int * int list) option
val compare : t -> t -> int
val check_high_card : Card.card list -> int list option
val check_one_pair : Card.card list -> int list option
val check_two_pair : Card.card list -> int list option
val check_three_kind : Card.card list -> int list option
val check_straight : Card.card list -> int list option
val check_flush : Card.card list -> int list option
val check_full_house : Card.card list -> int list option
val check_four_kind : Card.card list -> int list option
val check_straight_flush : Card.card list -> int list option
val check_royal_flush : Card.card list -> int list option
val calculate_hand : Card.card list -> Card.card list -> int * int list
