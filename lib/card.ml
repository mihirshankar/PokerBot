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
  | Ace

type suit =
  | Hearts
  | Diamonds
  | Clubs
  | Spades

type card = rank * suit
(* AF: A value of type [card] represents a single playing card from a standard
   52-card deck. The first element of the pair is the [rank] of the card, and
   the second element is the [suit]. For example, the value (Ace, Spades)
   represents the Ace of Spades.

   RI: Any [card] value must consist of a valid [rank] and a valid [suit], both
   drawn from their respective variant types. Because both [rank] and [suit] are
   algebraic data types with fixed constructors, the OCaml type system
   guarantees that all values of type [card] are valid by construction and no
   illegal state can be represented. *)

let rank_to_string = function
  | Two -> "2"
  | Three -> "3"
  | Four -> "4"
  | Five -> "5"
  | Six -> "6"
  | Seven -> "7"
  | Eight -> "8"
  | Nine -> "9"
  | Ten -> "T"
  | Jack -> "J"
  | Queen -> "Q"
  | King -> "K"
  | Ace -> "A"

let suit_to_string = function
  | Hearts -> "♡"
  | Diamonds -> "♢"
  | Clubs -> "♧"
  | Spades -> "♤"

let to_string (r, s) =
  Printf.sprintf "%s %s" (rank_to_string r) (suit_to_string s)

let rank_value (card : card) =
  match fst card with
  | Two -> 2
  | Three -> 3
  | Four -> 4
  | Five -> 5
  | Six -> 6
  | Seven -> 7
  | Eight -> 8
  | Nine -> 9
  | Ten -> 10
  | Jack -> 11
  | Queen -> 12
  | King -> 13
  | Ace -> 14

let get_rank card = fst card
let get_suit card = snd card
let compare card1 card2 = rank_value card1 - rank_value card2

let string_to_rank = function
  | "2" -> Two
  | "3" -> Three
  | "4" -> Four
  | "5" -> Five
  | "6" -> Six
  | "7" -> Seven
  | "8" -> Eight
  | "9" -> Nine
  | "10" -> Ten
  | "Jack" -> Jack
  | "Queen" -> Queen
  | "King" -> King
  | "Ace" -> Ace
  | _ -> raise (Invalid_argument "Invalid argument for rank")

let string_to_suit = function
  | "Hearts" -> Hearts
  | "Diamonds" -> Diamonds
  | "Clubs" -> Clubs
  | "Spades" -> Spades
  | _ -> raise (Invalid_argument "Invalid argument for suit")

let of_string s =
  try
    let parts = String.split_on_char ' ' s in
    match parts with
    | [ rank_str; "of"; suit_str ] ->
        (string_to_rank rank_str, string_to_suit suit_str)
    | _ -> raise (Invalid_argument "Invalid card format")
  with _ -> raise (Invalid_argument "Invalid card format")
