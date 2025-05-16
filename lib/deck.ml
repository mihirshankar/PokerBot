open Card

type deck = Card.card list

(* AF: A value of type [deck] represents an ordered sequence of playing cards.
   Each element in the list is a [Card.card], corresponding to a card in a
   standard 52-card deck. The head of the list represents the top of the deck;
   the tail represents the bottom. For example, the list [c1; c2; c3] means that
   c1 is the next card to be drawn.

   RI: A valid [deck] must contain no duplicate cards. Each [Card.card] must
   appear at most once in the list. All cards must be valid (rank, suit) pairs,
   which is ensured by the OCaml type system. However, uniqueness is not
   enforced by types and must be checked or enforced manually when creating,
   shuffling, or modifying the deck. *)

let create () : deck =
  let suits = [ Hearts; Diamonds; Clubs; Spades ] in
  let ranks =
    [
      Two;
      Three;
      Four;
      Five;
      Six;
      Seven;
      Eight;
      Nine;
      Ten;
      Jack;
      Queen;
      King;
      Ace;
    ]
  in
  List.concat
    (List.map
       (fun (r : Card.rank) ->
         List.map (fun (s : Card.suit) -> ((r, s) : card)) suits)
       ranks)

(** Inspiration for the below function:
    https://stackoverflow.com/questions/15095541/how-to-shuffle-list-in-on-in-ocaml*)
let shuffle deck =
  let randomized_deck = List.map (fun card -> (Random.bits (), card)) deck in
  let sorted_deck =
    List.sort (fun (r1, _) (r2, _) -> Int.compare r1 r2) randomized_deck
  in
  List.map snd sorted_deck

let draw (deck : deck) n =
  let rec take n acc rem =
    match (rem, n) with
    | [], _ -> (List.rev acc, [])
    | _, 0 -> (List.rev acc, rem)
    | h :: t, _ -> take (n - 1) (h :: acc) t
  in
  take n [] deck

let card_count deck = List.length deck
let is_empty deck = deck = []
