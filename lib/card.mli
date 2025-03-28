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
(**[get_suit card] returns the suit of the given card *)

val rank_value : card -> int
(**[rank_value card] converts the rank of a card into an integer value
   representing its rank, with 2 corresponding to 2 and 14 corresponding to Ace
*)

val to_string : card -> string
(** [to_string card] converts a card to its string representation *)

val of_string : string -> card
(** [of_string s] converts a string representation of a card to a card. Raises
    [Invalid_argument] if the string is invalid *)

val compare : card -> card -> int
(** [compare card1 card2] compares two cards by rank *)
