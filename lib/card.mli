type rank =
  | Two
  | Three
  | Four
  | Five
  | Six
  | Seven
  | Eight
  | Nine
  | Ten
  | Jack
  | Queen
  | King
  | Ace  (** Alias for the rank of a card *)

type suit =
  | Hearts
  | Diamonds
  | Clubs
  | Spades  (** Alias for the suit of a card *)

type card = rank * suit
(** Alias for a card with a rank and a suit *)

val get_suit : card -> suit
(** [get_suit card] returns the suit of the given card *)

val get_rank : card -> rank
(** [get_rank card] returns the rank of the given card *)

val rank_value : card -> int
(** [rank_value card] converts the rank of a card into an integer value
    representing its rank, with 2 corresponding to Two and 14 corresponding to
    Ace *)

val to_string : card -> string
(** [to_string card] converts a card to its string representation, e.g. "A ♤" *)

val of_string : string -> card
(** [of_string s] converts a string of the form "Rank of Suit" into a card.
    Raises [Invalid_argument "Invalid card format"] if the string is not valid
*)

val compare : card -> card -> int
(** [compare card1 card2] compares two cards by rank. Returns a positive integer
    if [card1] is stronger, negative if [card2] is stronger, and 0 if equal *)

val rank_to_string : rank -> string
(** [rank_to_string r] returns the one-character abbreviation of a rank, e.g.,
    "A" for Ace, "2" for Two, "T" for Ten *)

val suit_to_string : suit -> string
(** [suit_to_string s] returns the Unicode string representation of the suit,
    e.g., "♡" for Hearts *)

val string_to_rank : string -> rank
(** [string_to_rank s] converts a string to its corresponding [rank]. Accepts
    "2", ..., "10", "Jack", "Queen", "King", "Ace". Raises
    [Invalid_argument "Invalid argument for rank"] if the string is invalid *)

val string_to_suit : string -> suit
(** [string_to_suit s] converts a string to its corresponding [suit]. Accepts
    "Hearts", "Diamonds", "Clubs", "Spades". Raises
    [Invalid_argument "Invalid argument for suit"] if the string is invalid *)
