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
         ( "to_string should correctly format all rank-suit combinations"
         >:: fun _ ->
           assert_equal "A ♤" (to_string (Ace, Spades));
           assert_equal "2 ♡" (to_string (Two, Hearts));
           assert_equal "J ♢" (to_string (Jack, Diamonds));
           assert_equal "Q ♧" (to_string (Queen, Clubs)) );
         ( "get_rank should extract the correct rank from a card" >:: fun _ ->
           assert_equal King (get_rank (King, Spades));
           assert_equal Four (get_rank (Four, Clubs)) );
         ( "get_suit should extract the correct suit from a card" >:: fun _ ->
           assert_equal Spades (get_suit (Ten, Spades));
           assert_equal Diamonds (get_suit (Three, Diamonds)) );
         ( "compare should correctly identify stronger card" >:: fun _ ->
           assert (compare (Ace, Hearts) (Ten, Spades) > 0);
           assert (compare (Three, Hearts) (King, Spades) < 0);
           assert_equal 0 (compare (Nine, Clubs) (Nine, Diamonds)) );
         ( "rank_to_string should correctly convert each rank to its symbol"
         >:: fun _ ->
           assert_equal "2" (rank_to_string Two);
           assert_equal "3" (rank_to_string Three);
           assert_equal "4" (rank_to_string Four);
           assert_equal "5" (rank_to_string Five);
           assert_equal "6" (rank_to_string Six);
           assert_equal "7" (rank_to_string Seven);
           assert_equal "8" (rank_to_string Eight);
           assert_equal "9" (rank_to_string Nine);
           assert_equal "T" (rank_to_string Ten);
           assert_equal "J" (rank_to_string Jack);
           assert_equal "Q" (rank_to_string Queen);
           assert_equal "K" (rank_to_string King);
           assert_equal "A" (rank_to_string Ace) );
         ( "string_to_rank should correctly parse valid rank strings"
         >:: fun _ ->
           assert_equal Two (string_to_rank "2");
           assert_equal Three (string_to_rank "3");
           assert_equal Four (string_to_rank "4");
           assert_equal Five (string_to_rank "5");
           assert_equal Six (string_to_rank "6");
           assert_equal Seven (string_to_rank "7");
           assert_equal Eight (string_to_rank "8");
           assert_equal Nine (string_to_rank "9");
           assert_equal Ten (string_to_rank "10");
           assert_equal Jack (string_to_rank "Jack");
           assert_equal Queen (string_to_rank "Queen");
           assert_equal King (string_to_rank "King");
           assert_equal Ace (string_to_rank "Ace") );
         ( "string_to_suit should parse all valid suit strings" >:: fun _ ->
           assert_equal Hearts (string_to_suit "Hearts");
           assert_equal Diamonds (string_to_suit "Diamonds");
           assert_equal Clubs (string_to_suit "Clubs");
           assert_equal Spades (string_to_suit "Spades") );
         ( "string_to_rank should raise exception for invalid strings"
         >:: fun _ ->
           assert_raises (Invalid_argument "Invalid argument for rank")
             (fun () -> string_to_rank "A");
           assert_raises (Invalid_argument "Invalid argument for rank")
             (fun () -> string_to_rank "jack") );
         ( "string_to_suit should raise exception on bad input" >:: fun _ ->
           assert_raises (Invalid_argument "Invalid argument for suit")
             (fun () -> string_to_suit "Stars") );
         ( "of_string should parse valid card strings" >:: fun _ ->
           assert_equal (Queen, Spades) (of_string "Queen of Spades");
           assert_equal (Two, Hearts) (of_string "2 of Hearts") );
         ( "of_string should reject malformed card strings" >:: fun _ ->
           assert_raises (Invalid_argument "Invalid card format") (fun () ->
               of_string "Ace Spades");
           assert_raises (Invalid_argument "Invalid card format") (fun () ->
               of_string "foo bar baz") );
         ( "rank_value should match expected numerical value for each rank"
         >:: fun _ ->
           assert_equal 2 (rank_value (Two, Hearts));
           assert_equal 6 (rank_value (Six, Diamonds));
           assert_equal 8 (rank_value (Eight, Clubs));
           assert_equal 10 (rank_value (Ten, Clubs));
           assert_equal 12 (rank_value (Queen, Spades));
           assert_equal 14 (rank_value (Ace, Diamonds)) );
       ]

let hand_checking_tests =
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
         ( "If no valid hand exists, calculate_hand should fail" >:: fun _ ->
           assert_raises (Failure "No valid hand") (fun () ->
               calculate_hand [] []) );
       ]

let hand_helper_tests =
  "Hand helper functions testing suite"
  >::: [
         ( "get_hand should return the hand ranking from a hand record"
         >:: fun _ ->
           let h = { hand = Flush; strength = [ 14; 12; 10; 5; 2 ] } in
           assert_equal Flush (get_hand h) );
         ( "get_strength should return the strength list from a hand record"
         >:: fun _ ->
           let h = { hand = Straight; strength = [ 13 ] } in
           assert_equal [ 13 ] (get_strength h) );
         ( "get_hand_ranking returns correct variant for all valid rankings"
         >:: fun _ ->
           assert_equal HighCard (get_hand_ranking 0);
           assert_equal OnePair (get_hand_ranking 1);
           assert_equal TwoPair (get_hand_ranking 2);
           assert_equal ThreeKind (get_hand_ranking 3);
           assert_equal Straight (get_hand_ranking 4);
           assert_equal Flush (get_hand_ranking 5);
           assert_equal FullHouse (get_hand_ranking 6);
           assert_equal FourKind (get_hand_ranking 7);
           assert_equal StraightFlush (get_hand_ranking 8);
           assert_equal RoyalFlush (get_hand_ranking 9) );
         ( "If one hand is a pair and the other is high card, compare_hands \
            should correctly identify the winner"
         >:: fun _ ->
           let h1 = { hand = OnePair; strength = [ 11; 10; 9; 8 ] } in
           let h2 = { hand = HighCard; strength = [ 14; 13; 12; 9; 7 ] } in
           assert_equal 1 (compare_hands h1 h2) ~printer:string_of_int );
         ( "If both hands are equal in ranking and strength, compare_hands \
            should return 0 for a tie (split pot)"
         >:: fun _ ->
           let h1 = { hand = TwoPair; strength = [ 13; 12; 9 ] } in
           let h2 = { hand = TwoPair; strength = [ 13; 12; 9 ] } in
           assert_equal 0 (compare_hands h1 h2) ~printer:string_of_int );
         ( "compare_hands should return -1 when first hand is lower" >:: fun _ ->
           let h1 = { hand = OnePair; strength = [ 10 ] } in
           let h2 = { hand = TwoPair; strength = [ 3; 2 ] } in
           assert_equal (-1) (compare_hands h1 h2) );
         ( "compare_hands should return -1 in strength when h1 < h2 at second \
            value"
         >:: fun _ ->
           let h1 = { hand = OnePair; strength = [ 10; 8; 5 ] } in
           let h2 = { hand = OnePair; strength = [ 10; 9; 5 ] } in
           assert_equal (-1) (compare_hands h1 h2) );
         ( "compare_hands should return 1 when first hand is higher" >:: fun _ ->
           let h1 = { hand = Straight; strength = [ 9 ] } in
           let h2 = { hand = Flush; strength = [ 6; 5; 4; 3; 2 ] } in
           assert_equal 1 (compare_hands h2 h1) );
         ( "compare_hands should handle strength tie cases recursively"
         >:: fun _ ->
           let h1 = { hand = OnePair; strength = [ 10; 8; 5 ] } in
           let h2 = { hand = OnePair; strength = [ 10; 7; 6 ] } in
           assert_equal 1 (compare_hands h1 h2) );
         ( "compare_hands should fail if strength lists are mismatched"
         >:: fun _ ->
           let h1 = { hand = HighCard; strength = [ 10; 9; 8 ] } in
           let h2 = { hand = HighCard; strength = [ 10; 9 ] } in
           assert_raises (Failure "Lists in incorrect format") (fun () ->
               compare_hands h1 h2) );
         ( "get_hand_ranking should raise on invalid input" >:: fun _ ->
           assert_raises (Failure "Invalid ranking value") (fun () ->
               get_hand_ranking 10) );
         ( "take should return empty list when input list is empty" >:: fun _ ->
           assert_equal [] (take 3 []) );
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
         ( "Shuffling a deck should not change the number of cards" >:: fun _ ->
           let deck = Nlh.Deck.create () in
           let shuffled = Nlh.Deck.shuffle deck in
           assert_equal 52 (List.length shuffled) );
         ( "Shuffling a deck should result in a permutation of original deck"
         >:: fun _ ->
           let original = Nlh.Deck.create () in
           let shuffled = Nlh.Deck.shuffle original in
           List.iter
             (fun card ->
               assert_bool "Card missing after shuffle" (List.mem card shuffled))
             original;
           assert_equal 52 (List.length shuffled);
           assert_equal 52 (List.length original) );
         ( "Drawing more cards than in the deck returns as many as possible"
         >:: fun _ ->
           let deck = Nlh.Deck.create () in
           let drawn, remaining = Nlh.Deck.draw deck 60 in
           assert_equal 52 (List.length drawn);
           assert_equal 0 (List.length remaining) );
         ( "Drawing 0 cards should return empty list and original deck"
         >:: fun _ ->
           let deck = Nlh.Deck.create () in
           let drawn, remaining = Nlh.Deck.draw deck 0 in
           assert_equal [] drawn;
           assert_equal deck remaining );
         ( "Drawing all cards should leave an empty deck" >:: fun _ ->
           let deck = Nlh.Deck.create () in
           let _, remaining = Nlh.Deck.draw deck 52 in
           assert_equal true (Nlh.Deck.is_empty remaining) );
         ( "is_empty should return true only for an empty deck" >:: fun _ ->
           let empty_deck = [] in
           let full_deck = Nlh.Deck.create () in
           assert_bool "Empty deck should return true"
             (Nlh.Deck.is_empty empty_deck);
           assert_bool "Full deck should return false"
             (not (Nlh.Deck.is_empty full_deck)) );
         ( "card_count should return correct number after drawing" >:: fun _ ->
           let deck = Nlh.Deck.create () in
           let _, remaining = Nlh.Deck.draw deck 13 in
           assert_equal 39 (Nlh.Deck.card_count remaining) );
       ]

let gameState_tests =
  "Game state testing suite"
  >::: [
         ( "Creating a new game state should correctly initialize fields"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Alice" 100.0 1.0 in
           assert_equal "Alice" gs.player;
           assert_equal 100.0 gs.bankroll_player;
           assert_equal 100.0 gs.bankroll_bot;
           assert_equal 0.0 gs.pot_size;
           assert_equal 1.0 gs.small_blind_amount;
           assert_equal 2.0 gs.big_blind_amount;
           assert_equal true gs.player_first );
         ( "update_player should toggle player_first field" >:: fun _ ->
           let gs = Nlh.GameState.create "Bob" 50.0 0.5 in
           let gs_updated = Nlh.GameState.update_player gs in
           assert_equal false gs_updated.player_first;
           let gs_updated_again = Nlh.GameState.update_player gs_updated in
           assert_equal true gs_updated_again.player_first );
         ( "update_pot should update pot size with positive value" >:: fun _ ->
           let gs = Nlh.GameState.create "Carol" 25.0 1.0 in
           let updated_gs = Nlh.GameState.update_pot gs 10.5 in
           assert_equal 10.5 updated_gs.pot_size );
         ( "update_pot should update pot size to zero" >:: fun _ ->
           let gs = Nlh.GameState.create "David" 25.0 1.0 in
           let updated_gs = Nlh.GameState.update_pot gs 0.0 in
           assert_equal 0.0 updated_gs.pot_size );
         ( "update_pot should accept negative values (even if unrealistic)"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Eve" 25.0 1.0 in
           let updated_gs = Nlh.GameState.update_pot gs (-5.0) in
           assert_equal (-5.0) updated_gs.pot_size );
         ( "update_player_bankroll should add to player bankroll when \
            bot_cond=false"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Frank" 30.0 1.0 in
           let updated_gs = Nlh.GameState.update_player_bankroll gs false 5.0 in
           assert_equal 35.0 updated_gs.bankroll_player;
           assert_equal 30.0 updated_gs.bankroll_bot );
         ( "update_player_bankroll should add to bot bankroll when bot_cond=true"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Grace" 40.0 2.0 in
           let updated_gs = Nlh.GameState.update_player_bankroll gs true 10.0 in
           assert_equal 50.0 updated_gs.bankroll_bot;
           assert_equal 40.0 updated_gs.bankroll_player );
         ( "update_player_bankroll should handle negative additions" >:: fun _ ->
           let gs = Nlh.GameState.create "Hank" 100.0 5.0 in
           let updated_gs =
             Nlh.GameState.update_player_bankroll gs false (-20.0)
           in
           assert_equal 80.0 updated_gs.bankroll_player );
         ( "Ensure that update_pot does not change bankroll or player_first"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Ivy" 60.0 2.0 in
           let updated_gs = Nlh.GameState.update_pot gs 15.0 in
           assert_equal 60.0 updated_gs.bankroll_bot;
           assert_equal 60.0 updated_gs.bankroll_player;
           assert_equal true updated_gs.player_first );
         ( "Ensure that update_player_bankroll does not change pot size"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Jake" 75.0 1.5 in
           let updated_gs = Nlh.GameState.update_player_bankroll gs true 25.0 in
           assert_equal 0.0 updated_gs.pot_size );
       ]

let _ =
  let open OUnit2 in
  run_test_tt_main
    ("PriorityQueue tests"
    >::: [
           card_tests;
           deck_tests;
           hand_checking_tests;
           hand_helper_tests;
           gameState_tests;
         ])
