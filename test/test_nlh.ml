open OUnit2
open Nlh.Card
open Nlh.Deck
open Nlh.Hand
open Nlh.GameState

(** [int_print lst] prints out the values of an int list option, either
    outputting the string version of the list if it exists or None if not*)
let int_print (index, strength) =
  let strength_str = String.concat "; " (List.map string_of_int strength) in
  Printf.sprintf "(%d, [%s])" index strength_str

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
         ( "If the highest attainable hand is a royal flush, the royal flush \
            hand checking function should find it"
         >:: fun _ ->
           let hole = [ (Ace, Hearts); (King, Hearts) ] in
           let board =
             [
               (Ten, Hearts);
               (Jack, Hearts);
               (Queen, Hearts);
               (Two, Spades);
               (Nine, Spades);
             ]
           in
           let expected = (9, [ 14 ]) in
           assert_equal expected (calculate_hand board hole) ~printer:int_print
         );
         ( "If the highest attainable hand is a straight flush, the straight \
            flush hand checking function should find it"
         >:: fun _ ->
           let hole = [ (Ace, Diamonds); (King, Hearts) ] in
           let board =
             [
               (Ten, Hearts);
               (Jack, Hearts);
               (Queen, Hearts);
               (Two, Spades);
               (Nine, Hearts);
             ]
           in
           let expected = (8, [ 13 ]) in
           assert_equal expected (calculate_hand board hole) ~printer:int_print
         );
         ( "If the highest attainable hand is a four of a kind, the four of a \
            kind hand checking function should find it"
         >:: fun _ ->
           let hole = [ (Ace, Diamonds); (Ace, Hearts) ] in
           let board =
             [
               (Ace, Spades);
               (Ace, Clubs);
               (Queen, Hearts);
               (Two, Spades);
               (Nine, Hearts);
             ]
           in
           let expected = (7, [ 14; 12 ]) in
           assert_equal expected (calculate_hand board hole) ~printer:int_print
         );
         ( "If the highest attainable hand is a full house, the full house \
            hand checking function should find it"
         >:: fun _ ->
           let hole = [ (King, Hearts); (King, Diamonds) ] in
           let board =
             [
               (King, Spades);
               (Nine, Clubs);
               (Nine, Hearts);
               (Two, Spades);
               (Four, Diamonds);
             ]
           in
           let expected = (6, [ 13; 9 ]) in
           assert_equal expected (calculate_hand board hole) ~printer:int_print
         );
         ( "If the highest attainable hand is a flush,\n\
           \            the flush hand checking function sohuld find it"
         >:: fun _ ->
           let hole = [ (Ace, Hearts); (King, Hearts) ] in
           let board = [ (Queen, Hearts); (Two, Hearts); (Ten, Hearts) ] in
           let expected = (5, [ 14; 13; 12; 10; 2 ]) in
           assert_equal expected (calculate_hand board hole) ~printer:int_print
         );
         ( "If the highest attainable hand is a straight, the straight hand \
            checking function sohuld find it"
         >:: fun _ ->
           let hole = [ (Ace, Hearts); (King, Diamonds) ] in
           let board = [ (Queen, Clubs); (Jack, Spades); (Ten, Hearts) ] in
           let expected = (4, [ 14 ]) in
           assert_equal expected (calculate_hand board hole) ~printer:int_print
         );
         ( "If the highest attainable hand is a three of a kind, the three of \
            a kind hand checking function should find it"
         >:: fun _ ->
           let hole = [ (Queen, Hearts); (Nine, Diamonds) ] in
           let board =
             [
               (Queen, Spades);
               (Ten, Clubs);
               (Queen, Diamonds);
               (Five, Spades);
               (Two, Clubs);
             ]
           in
           let expected = (3, [ 12; 10; 9 ]) in
           assert_equal expected (calculate_hand board hole) ~printer:int_print
         );
         ( "If the highest attainable hand is a two-pair, the two-pair hand \
            checking function should find it"
         >:: fun _ ->
           let hole = [ (Ace, Hearts); (Ace, Diamonds) ] in
           let board = [ (King, Clubs); (King, Spades); (Ten, Hearts) ] in
           let expected = (2, [ 14; 13; 10 ]) in
           assert_equal expected (calculate_hand board hole) ~printer:int_print
         );
         ( "If the highest attainable hand is a one pair, the one pair hand \
            checking function should find it"
         >:: fun _ ->
           let hole = [ (Ace, Hearts); (Ace, Diamonds) ] in
           let board = [ (King, Clubs); (Queen, Spades); (Nine, Hearts) ] in
           let expected = (1, [ 14; 13; 12; 9 ]) in
           assert_equal expected (calculate_hand board hole) ~printer:int_print
         );
         ( "If the highest attainable hand is a high card, the high card hand \
            checking function should find it"
         >:: fun _ ->
           let hole = [ (Ace, Diamonds); (Seven, Clubs) ] in
           let board = [ (Queen, Hearts); (Ten, Spades); (Nine, Diamonds) ] in
           let expected = (0, [ 14; 12; 10; 9; 7 ]) in
           assert_equal expected (calculate_hand board hole) ~printer:int_print
         );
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
         ( "Creating a new\n\
           \   game state should update all record values  associated with the \
            new game\n\
           \   state"
         >:: fun _ ->
           let game_state = Nlh.GameState.create "Alice" 0.01 10.0 in
           assert_equal "Alice" game_state.player;
           assert_equal 10.0 game_state.bankroll_bot;
           assert_equal 10.0 game_state.bankroll_player;
           assert_equal 0.0 game_state.pot_size );
       ]

let _ =
  let open OUnit2 in
  run_test_tt_main
    ("PriorityQueue tests" >::: [ card_tests; deck_tests; hand_tests ])
