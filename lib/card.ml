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

let rank_to_string = function
  | Two -> "2"
  | Three -> "3"
  | Four -> "4"
  | Five -> "5"
  | Six -> "6"
  | Seven -> "7"
  | Eight -> "8"
  | Nine -> "9"
  | Ten -> "10"
  | Jack -> "Jack"
  | Queen -> "Queen"
  | King -> "King"
  | Ace -> "Ace"

let suit_to_string = function
  | Hearts -> "Hearts"
  | Diamonds -> "Diamonds"
  | Clubs -> "Clubs"
  | Spades -> "Spades"

let to_string (r, s) =
  Printf.sprintf "%s of %s" (rank_to_string r) (suit_to_string s)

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
