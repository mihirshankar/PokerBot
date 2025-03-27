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

val to_string : card -> string
(** [to_string card] converts a card to its string representation *)

val of_string : string -> card
(** [of_string s] converts a string representation of a card to a card. Raises
    [Invalid_argument] if the string is invalid *)

val compare : card -> card -> int
(** [compare card1 card2] compares two cards by rank *)
