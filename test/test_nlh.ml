open OUnit2
open Nlh.Card
open Nlh.Deck
open Nlh.Hand
open Nlh.GameState

(** [int_print lst] prints out the values of an int list option, either
    outputting the string version of the list if it exists or None if not*)
let int_print lst =
  match lst with
  | None -> "None"
  | Some lst -> "Some [" ^ String.concat "; " (List.map string_of_int lst) ^ "]"

let card_tests =
  "Card testing suite"
  >::: [
         ( "rank_value should return the corresponding integer rank value for \
            a card rank"
         >:: fun _ ->
           assert_equal 14 (rank_value (Ace, Hearts)) ~printer:string_of_int;
           assert_equal 11 (rank_value (Jack, Diamonds)) ~printer:string_of_int;
           assert_equal 2 (rank_value (Two, Spades)) ~printer:string_of_int );
         ( "of_string should produce the corresponding card based on an input \
            string"
         >:: fun _ ->
           assert_equal (Ace, Spades)
             (of_string "Ace of Spades")
             ~printer:Nlh.Card.to_string;
           assert_equal (Ten, Hearts) (of_string "10 of Hearts")
             ~printer:Nlh.Card.to_string;
           assert_raises (Invalid_argument "Invalid card format") (fun () ->
               of_string "Invalid") );
       ]

let hand_tests =
  "Hand testing suite"
  >::: [
         ( "If the highest attainable hand is a two-pair, the two-pair hand \
            checking function should find it"
         >:: fun _ ->
           let total =
             [
               (Ace, Hearts);
               (Ace, Diamonds);
               (King, Clubs);
               (King, Spades);
               (Ten, Hearts);
             ]
           in
           assert_equal
             (Some [ 14; 13; 10 ])
             (check_two_pair total) ~printer:int_print );
         ( "If the highest attainable hand is a straight, the straight hand \
            checking function sohuld find it"
         >:: fun _ ->
           let total =
             [
               (Ace, Hearts);
               (King, Diamonds);
               (Queen, Clubs);
               (Jack, Spades);
               (Ten, Hearts);
             ]
           in
           assert_equal (Some [ 14 ]) (check_straight total) ~printer:int_print
         );
         ( "If the highest attainable hand is a flush, the flush hand checking \
            function sohuld find it"
         >:: fun _ ->
           let total =
             [
               (Ace, Hearts);
               (King, Hearts);
               (Queen, Hearts);
               (Two, Hearts);
               (Ten, Hearts);
             ]
           in
           assert_equal
             (Some [ 14; 13; 12; 10; 2 ])
             (check_flush total) ~printer:int_print );
       ]

let deck_tests =
  "Deck testing suite"
  >::: [
         ( "Creating a new deck should create a deck of 52 cards" >:: fun _ ->
           let deck = Nlh.Deck.create () in
           assert_equal 52 (card_count deck) );
         ( "Drawing cards from the deck should return a list containing those \
            cards and the reamining deck"
         >:: fun _ ->
           let deck = Nlh.Deck.create () in
           let hand, remaining_deck = draw deck 5 in
           assert_equal 5 (List.length hand);
           assert_equal 47 (card_count remaining_deck) );
       ]

let gameState_tests =
  "Game state testing suite"
  >::: [
         ( "Creating a new game state should update all record values \
            associated with the new game state"
         >:: fun _ ->
           let game_state = Nlh.GameState.create "Alice" "Bob" 0.01 10.0 in
           assert_equal "Alice" game_state.player1;
           assert_equal "Bob" game_state.player2;
           assert_equal 10.0 game_state.bankroll_p1;
           assert_equal 10.0 game_state.bankroll_p2;
           assert_equal 0.0 game_state.pot_size );
       ]

let _ =
  let open OUnit2 in
  run_test_tt_main
    ("PriorityQueue tests"
    >::: [ card_tests; deck_tests; hand_tests; gameState_tests ])
