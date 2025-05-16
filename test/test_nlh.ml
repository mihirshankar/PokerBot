open OUnit2
open Nlh.Card
open Nlh.Deck
open Nlh.Hand
open Nlh.GameState
open QCheck
open Nlh.Equity
open Nlh.Solver
open Nlh.Equilibrium.Equilibrium
open Nlh.Buckets

(** [int_print lst] prints out the values of an int list option, either
    outputting the string version of the list if it exists or None if not*)
let int_print (index, strength) =
  let strength_str = String.concat "; " (List.map string_of_int strength) in
  Printf.sprintf "(%d, [%s])" index strength_str

(** [list_print lst] prints out the values of an int list*)
let int_list_print lst = String.concat ";" (List.map string_of_int lst)

(** [full_card_compare c1 c2] compares two cards by rank first and then by suit
    if ranks are equal (for testing purposes only, since this is not a useful
    comparison function in the actual game). *)
let full_card_compare (r1, s1) (r2, s2) =
  match Stdlib.compare r1 r2 with
  | 0 -> Stdlib.compare s1 s2
  | x -> x

(** [prune_deck h1 h2] creates a deck without the cards in [h1] and [h2]. *)
let prune_deck h1 h2 =
  let d0 = Nlh.Deck.create () in
  List.filter
    (fun c -> c <> fst h1 && c <> snd h1 && c <> fst h2 && c <> snd h2)
    d0

(** [make_test (label, (h1a, h1b), (h2a, h2b))] creates OUnit2 test cases for
    hero vs. villain equities, ensuring that they sum to 1 or within a very
    small margin of 1. *)
let make_test (label, (h1a, h1b), (h2a, h2b)) =
  label >:: fun _ ->
  let deck = prune_deck (h1a, h1b) (h2a, h2b) in
  let eq = equity_exact (h1a, h1b) (h2a, h2b) deck in
  let (w1, w2), t = eq in
  Printf.printf "%s: Hero equity = %.4f\n%!" label w1;
  let sum = w1 +. w2 +. t in
  assert_bool
    (Printf.sprintf "%s: sum to 1, got %.6f" label sum)
    (abs_float (sum -. 1.0) < 1e-4)

let equity_tests =
  "Equity calculator testing suite"
  >::: [
         make_test
           ( "AA vs KK",
             ((Ace, Spades), (Ace, Hearts)),
             ((King, Spades), (King, Hearts)) );
         make_test
           ( "AKs vs QJs",
             ((Ace, Hearts), (King, Hearts)),
             ((Queen, Spades), (Jack, Spades)) );
         make_test
           ( "TT vs 99",
             ((Ten, Clubs), (Ten, Diamonds)),
             ((Nine, Clubs), (Nine, Diamonds)) );
         make_test
           ( "76s vs 65s",
             ((Seven, Spades), (Six, Spades)),
             ((Six, Clubs), (Five, Clubs)) );
         make_test
           ( "AKo vs AQo",
             ((Ace, Diamonds), (King, Clubs)),
             ((Ace, Clubs), (Queen, Spades)) );
         make_test
           ( "A5s vs 33",
             ((Ace, Clubs), (Five, Clubs)),
             ((Three, Hearts), (Three, Spades)) );
         make_test
           ( "KTs vs JTs",
             ((King, Hearts), (Ten, Hearts)),
             ((Jack, Diamonds), (Ten, Diamonds)) );
         make_test
           ( "QJo vs KQo",
             ((Queen, Hearts), (Jack, Hearts)),
             ((King, Diamonds), (Queen, Diamonds)) );
         make_test
           ( "22 vs 33",
             ((Two, Clubs), (Two, Diamonds)),
             ((Three, Clubs), (Three, Diamonds)) );
         make_test
           ( "88 vs 77",
             ((Eight, Spades), (Eight, Clubs)),
             ((Seven, Hearts), (Seven, Diamonds)) );
         make_test
           ( "ATs vs A6s",
             ((Ace, Spades), (Ten, Spades)),
             ((Ace, Diamonds), (Six, Diamonds)) );
         make_test
           ( "ATo vs A6o",
             ((Ace, Hearts), (Ten, Clubs)),
             ((Ace, Clubs), (Six, Hearts)) );
         make_test
           ( "KJo vs QTo",
             ((King, Spades), (Jack, Diamonds)),
             ((Queen, Clubs), (Ten, Hearts)) );
         make_test
           ( "J9s vs T8s",
             ((Jack, Hearts), (Nine, Hearts)),
             ((Ten, Clubs), (Eight, Clubs)) );
         make_test
           ( "54s vs 43s",
             ((Five, Clubs), (Four, Clubs)),
             ((Four, Diamonds), (Three, Diamonds)) );
         make_test
           ( "98o vs 87o",
             ((Nine, Diamonds), (Eight, Clubs)),
             ((Eight, Hearts), (Seven, Spades)) );
         make_test
           ( "KK vs QQ",
             ((King, Clubs), (King, Diamonds)),
             ((Queen, Hearts), (Queen, Spades)) );
         make_test
           ( "QJs vs QJo",
             ((Queen, Clubs), (Jack, Clubs)),
             ((Queen, Hearts), (Jack, Diamonds)) );
         make_test
           ( "99 vs 66",
             ((Nine, Spades), (Nine, Hearts)),
             ((Six, Clubs), (Six, Diamonds)) );
         make_test
           ( "33 vs 22",
             ((Three, Diamonds), (Three, Clubs)),
             ((Two, Hearts), (Two, Spades)) );
       ]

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
         ( "to_string should correctly format rank-suit combinations"
         >:: fun _ ->
           assert_equal "A ♤" (to_string (Ace, Spades)) ~printer:Fun.id;
           assert_equal "2 ♡" (to_string (Two, Hearts)) ~printer:Fun.id;
           assert_equal "J ♢" (to_string (Jack, Diamonds)) ~printer:Fun.id;
           assert_equal "Q ♧" (to_string (Queen, Clubs)) ~printer:Fun.id );
         ( "get_rank should extract the correct rank from a card" >:: fun _ ->
           assert_equal King (get_rank (King, Spades)) ~printer:rank_to_string;
           assert_equal Four (get_rank (Four, Clubs)) ~printer:rank_to_string );
         ( "get_suit should extract the correct suit from a card" >:: fun _ ->
           assert_equal Spades (get_suit (Ten, Spades)) ~printer:suit_to_string;
           assert_equal Diamonds
             (get_suit (Three, Diamonds))
             ~printer:suit_to_string );
         ( "compare should correctly identify stronger card" >:: fun _ ->
           assert (compare (Ace, Hearts) (Ten, Spades) > 0);
           assert (compare (Three, Hearts) (King, Spades) < 0);
           assert_equal 0
             (compare (Nine, Clubs) (Nine, Diamonds))
             ~printer:string_of_int );
         ( "rank_to_string should correctly convert each rank to its symbol"
         >:: fun _ ->
           assert_equal "2" (rank_to_string Two) ~printer:Fun.id;
           assert_equal "3" (rank_to_string Three) ~printer:Fun.id;
           assert_equal "4" (rank_to_string Four) ~printer:Fun.id;
           assert_equal "5" (rank_to_string Five) ~printer:Fun.id;
           assert_equal "6" (rank_to_string Six) ~printer:Fun.id;
           assert_equal "7" (rank_to_string Seven) ~printer:Fun.id;
           assert_equal "8" (rank_to_string Eight) ~printer:Fun.id;
           assert_equal "9" (rank_to_string Nine) ~printer:Fun.id;
           assert_equal "T" (rank_to_string Ten) ~printer:Fun.id;
           assert_equal "J" (rank_to_string Jack) ~printer:Fun.id;
           assert_equal "Q" (rank_to_string Queen) ~printer:Fun.id;
           assert_equal "K" (rank_to_string King) ~printer:Fun.id;
           assert_equal "A" (rank_to_string Ace) ~printer:Fun.id );
         ( "string_to_rank should correctly parse valid rank strings"
         >:: fun _ ->
           assert_equal Two (string_to_rank "2") ~printer:rank_to_string;
           assert_equal Three (string_to_rank "3") ~printer:rank_to_string;
           assert_equal Four (string_to_rank "4") ~printer:rank_to_string;
           assert_equal Five (string_to_rank "5") ~printer:rank_to_string;
           assert_equal Six (string_to_rank "6") ~printer:rank_to_string;
           assert_equal Seven (string_to_rank "7") ~printer:rank_to_string;
           assert_equal Eight (string_to_rank "8") ~printer:rank_to_string;
           assert_equal Nine (string_to_rank "9") ~printer:rank_to_string;
           assert_equal Ten (string_to_rank "10") ~printer:rank_to_string;
           assert_equal Jack (string_to_rank "Jack") ~printer:rank_to_string;
           assert_equal Queen (string_to_rank "Queen") ~printer:rank_to_string;
           assert_equal King (string_to_rank "King") ~printer:rank_to_string;
           assert_equal Ace (string_to_rank "Ace") ~printer:rank_to_string );
         ( "string_to_suit should parse all valid suit strings" >:: fun _ ->
           assert_equal Hearts (string_to_suit "Hearts") ~printer:suit_to_string;
           assert_equal Diamonds
             (string_to_suit "Diamonds")
             ~printer:suit_to_string;
           assert_equal Clubs (string_to_suit "Clubs") ~printer:suit_to_string;
           assert_equal Spades (string_to_suit "Spades") ~printer:suit_to_string
         );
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
           assert_equal (Queen, Spades)
             (of_string "Queen of Spades")
             ~printer:Nlh.Card.to_string;
           assert_equal (Two, Hearts) (of_string "2 of Hearts")
             ~printer:Nlh.Card.to_string );
         ( "of_string should reject malformed card strings" >:: fun _ ->
           assert_raises (Invalid_argument "Invalid card format") (fun () ->
               of_string "Ace Spades");
           assert_raises (Invalid_argument "Invalid card format") (fun () ->
               of_string "foo bar baz") );
         ( "rank_value should match the expected numerical value for each rank"
         >:: fun _ ->
           assert_equal 2 (rank_value (Two, Hearts)) ~printer:string_of_int;
           assert_equal 6 (rank_value (Six, Diamonds)) ~printer:string_of_int;
           assert_equal 8 (rank_value (Eight, Clubs)) ~printer:string_of_int;
           assert_equal 10 (rank_value (Ten, Clubs)) ~printer:string_of_int;
           assert_equal 12 (rank_value (Queen, Spades)) ~printer:string_of_int;
           assert_equal 14 (rank_value (Ace, Diamonds)) ~printer:string_of_int
         );
       ]

let hand_checking_tests =
  "Hand checking suite"
  >::: [
         ( "Royal flush is correctly detected" >:: fun _ ->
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
           assert_equal (9, [ 14 ])
             (calculate_hand board hole)
             ~printer:int_print );
         ( "Straight flush is correctly detected" >:: fun _ ->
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
           assert_equal (8, [ 13 ])
             (calculate_hand board hole)
             ~printer:int_print );
         ( "Four of a kind is correctly detected" >:: fun _ ->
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
           assert_equal
             (7, [ 14; 12 ])
             (calculate_hand board hole)
             ~printer:int_print );
         ( "Full house is correctly detected" >:: fun _ ->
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
           assert_equal
             (6, [ 13; 9 ])
             (calculate_hand board hole)
             ~printer:int_print );
         ( "Flush is correctly detected" >:: fun _ ->
           let hole = [ (Ace, Hearts); (King, Hearts) ] in
           let board = [ (Queen, Hearts); (Two, Hearts); (Ten, Hearts) ] in
           assert_equal
             (5, [ 14; 13; 12; 10; 2 ])
             (calculate_hand board hole)
             ~printer:int_print );
         ( "Straight is correctly detected" >:: fun _ ->
           let hole = [ (Ace, Hearts); (King, Diamonds) ] in
           let board = [ (Queen, Clubs); (Jack, Spades); (Ten, Hearts) ] in
           assert_equal (4, [ 14 ])
             (calculate_hand board hole)
             ~printer:int_print );
         ( "Three of a kind is correctly detected" >:: fun _ ->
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
           assert_equal
             (3, [ 12; 10; 9 ])
             (calculate_hand board hole)
             ~printer:int_print );
         ( "Two pair is correctly detected" >:: fun _ ->
           let hole = [ (Ace, Hearts); (Ace, Diamonds) ] in
           let board = [ (King, Clubs); (King, Spades); (Ten, Hearts) ] in
           assert_equal
             (2, [ 14; 13; 10 ])
             (calculate_hand board hole)
             ~printer:int_print );
         ( "One pair is correctly detected" >:: fun _ ->
           let hole = [ (Ace, Hearts); (Ace, Diamonds) ] in
           let board = [ (King, Clubs); (Queen, Spades); (Nine, Hearts) ] in
           assert_equal
             (1, [ 14; 13; 12; 9 ])
             (calculate_hand board hole)
             ~printer:int_print );
         ( "High card is correctly detected" >:: fun _ ->
           let hole = [ (Ace, Diamonds); (Seven, Clubs) ] in
           let board = [ (Queen, Hearts); (Ten, Spades); (Nine, Diamonds) ] in
           assert_equal
             (0, [ 14; 12; 10; 9; 7 ])
             (calculate_hand board hole)
             ~printer:int_print );
         ( "No valid hand case" >:: fun _ ->
           assert_raises (Failure "No valid hand") (fun () ->
               calculate_hand [] []) );
       ]

let hand_helper_tests =
  "Hand helper functions testing suite"
  >::: [
         ( "get_hand should return the hand ranking from a hand record"
         >:: fun _ ->
           let h = { hand = Flush; strength = [ 14; 12; 10; 5; 2 ] } in
           assert_equal Flush (get_hand h) ~printer:string_of_hand_ranking );
         ( "get_strength should return the strength list from a hand record"
         >:: fun _ ->
           let h = { hand = Straight; strength = [ 13 ] } in
           assert_equal [ 13 ] (get_strength h) ~printer:int_list_print );
         ( "get_hand_ranking returns correct variant for all valid rankings"
         >:: fun _ ->
           assert_equal HighCard (get_hand_ranking 0)
             ~printer:string_of_hand_ranking;
           assert_equal OnePair (get_hand_ranking 1)
             ~printer:string_of_hand_ranking;
           assert_equal TwoPair (get_hand_ranking 2)
             ~printer:string_of_hand_ranking;
           assert_equal ThreeKind (get_hand_ranking 3)
             ~printer:string_of_hand_ranking;
           assert_equal Straight (get_hand_ranking 4)
             ~printer:string_of_hand_ranking;
           assert_equal Flush (get_hand_ranking 5)
             ~printer:string_of_hand_ranking;
           assert_equal FullHouse (get_hand_ranking 6)
             ~printer:string_of_hand_ranking;
           assert_equal FourKind (get_hand_ranking 7)
             ~printer:string_of_hand_ranking;
           assert_equal StraightFlush (get_hand_ranking 8)
             ~printer:string_of_hand_ranking;
           assert_equal RoyalFlush (get_hand_ranking 9)
             ~printer:string_of_hand_ranking );
         ( "compare_hands should correctly identify the winner if one hand is \
            a pair and the other is high card, "
         >:: fun _ ->
           let h1 = { hand = OnePair; strength = [ 11; 10; 9; 8 ] } in
           let h2 = { hand = HighCard; strength = [ 14; 13; 12; 9; 7 ] } in
           assert_equal 1 (compare_hands h1 h2) ~printer:string_of_int );
         ( "compare_hands should return 0 for a tie (split pot) if both hands \
            are equal in ranking and strength"
         >:: fun _ ->
           let h1 = { hand = TwoPair; strength = [ 13; 12; 9 ] } in
           let h2 = { hand = TwoPair; strength = [ 13; 12; 9 ] } in
           assert_equal 0 (compare_hands h1 h2) ~printer:string_of_int );
         ( "compare_hands should return -1 when first hand is lower" >:: fun _ ->
           let h1 = { hand = OnePair; strength = [ 10 ] } in
           let h2 = { hand = TwoPair; strength = [ 3; 2 ] } in
           assert_equal (-1) (compare_hands h1 h2) ~printer:string_of_int );
         ( "compare_hands should return -1 in strength when h1 < h2 at second \
            value"
         >:: fun _ ->
           let h1 = { hand = OnePair; strength = [ 10; 8; 5 ] } in
           let h2 = { hand = OnePair; strength = [ 10; 9; 5 ] } in
           assert_equal (-1) (compare_hands h1 h2) ~printer:string_of_int );
         ( "compare_hands should return 1 when first hand is higher" >:: fun _ ->
           let h1 = { hand = Straight; strength = [ 9 ] } in
           let h2 = { hand = Flush; strength = [ 6; 5; 4; 3; 2 ] } in
           assert_equal 1 (compare_hands h2 h1) ~printer:string_of_int );
         ( "compare_hands should handle strength tie cases recursively"
         >:: fun _ ->
           let h1 = { hand = OnePair; strength = [ 10; 8; 5 ] } in
           let h2 = { hand = OnePair; strength = [ 10; 7; 6 ] } in
           assert_equal 1 (compare_hands h1 h2) ~printer:string_of_int );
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
           assert_equal [] (take 3 []) ~printer:int_list_print );
       ]

let deck_tests =
  "Deck testing suite"
  >::: [
         ( "Creating a new deck should create a deck of 52 cards" >:: fun _ ->
           let deck = Nlh.Deck.create () in
           assert_equal 52 (card_count deck) ~printer:string_of_int );
         ( "Drawing 0 cards should return empty list and the original deck"
         >:: fun _ ->
           let deck = Nlh.Deck.create () in
           let drawn, remaining = Nlh.Deck.draw deck 0 in
           assert_equal [] drawn ~printer:(fun _ -> "[]");
           assert_equal deck remaining ~printer:(fun _ -> "deck") );
         ( "Drawing all cards should leave an empty deck" >:: fun _ ->
           let deck = Nlh.Deck.create () in
           let _, remaining = Nlh.Deck.draw deck 52 in
           assert_equal true
             (Nlh.Deck.is_empty remaining)
             ~printer:string_of_bool );
         ( "card_count should return correct number after drawing" >:: fun _ ->
           let deck = Nlh.Deck.create () in
           let _, remaining = Nlh.Deck.draw deck 13 in
           assert_equal 39
             (Nlh.Deck.card_count remaining)
             ~printer:string_of_int );
         ( "is_empty should return true only for an empty deck" >:: fun _ ->
           let empty_deck = [] in
           let full_deck = Nlh.Deck.create () in
           assert_bool "Empty deck is true" (Nlh.Deck.is_empty empty_deck);
           assert_bool "Full deck is false" (not (Nlh.Deck.is_empty full_deck))
         );
       ]

let qcheck_deck_tests =
  "Deck testing suite with QCheck randomized testing"
  >::: [
         QCheck_ounit.to_ounit2_test
           (Test.make ~name:"Shuffle preserves all cards" QCheck.unit (fun () ->
                let deck = Nlh.Deck.create () in
                let shuffled = Nlh.Deck.shuffle deck in
                let original_sorted = List.sort full_card_compare deck in
                let shuffled_sorted = List.sort full_card_compare shuffled in
                original_sorted = shuffled_sorted));
         QCheck_ounit.to_ounit2_test
           (Test.make ~name:"Drawing should preserve deck size" (int_bound 52)
              (fun n ->
                let deck = Nlh.Deck.create () in
                let drawn, remaining = Nlh.Deck.draw deck n in
                List.length drawn + List.length remaining = 52));
         QCheck_ounit.to_ounit2_test
           (Test.make ~name:"Repeated shuffling should change order" unit
              (fun () ->
                let deck = Nlh.Deck.create () in
                let shuffled1 = Nlh.Deck.shuffle deck in
                let shuffled2 = Nlh.Deck.shuffle deck in
                shuffled1 <> shuffled2));
         QCheck_ounit.to_ounit2_test
           (Test.make ~name:"Drawing all cards should empty deck" unit
              (fun () ->
                let deck = Nlh.Deck.create () in
                let drawn, remaining = Nlh.Deck.draw deck 52 in
                List.length drawn = 52 && Nlh.Deck.is_empty remaining));
         QCheck_ounit.to_ounit2_test
           (Test.make ~name:"Drawing fewer cards should leave correct remaining"
              (int_bound 52) (fun n ->
                let deck = Nlh.Deck.create () in
                let drawn, remaining = Nlh.Deck.draw deck n in
                List.length remaining = 52 - n));
         QCheck_ounit.to_ounit2_test
           (Test.make ~name:"Deck should contain unique cards after shuffle"
              QCheck.unit (fun () ->
                let shuffled = Nlh.Deck.shuffle (Nlh.Deck.create ()) in
                let sorted = List.sort full_card_compare shuffled in
                let rec no_dupes lst =
                  match lst with
                  | [] | [ _ ] -> true
                  | h1 :: h2 :: r ->
                      if full_card_compare h1 h2 = 0 then false
                      else no_dupes (h2 :: r)
                in
                no_dupes sorted));
       ]

let gameState_tests =
  "Game state testing suite"
  >::: [
         ( "Creating a new game state should correctly initialize fields"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Peter" 100.0 1.0 in
           assert_equal "Peter" gs.player ~printer:(fun x -> x);
           assert_equal 100.0 gs.bankroll_player ~printer:string_of_float;
           assert_equal 100.0 gs.bankroll_bot ~printer:string_of_float;
           assert_equal 0.0 gs.pot_size ~printer:string_of_float;
           assert_equal 1.0 gs.small_blind_amount ~printer:string_of_float;
           assert_equal 2.0 gs.big_blind_amount ~printer:string_of_float;
           assert_equal true gs.player_first ~printer:string_of_bool );
         ( "update_player should toggle player_first field" >:: fun _ ->
           let gs = Nlh.GameState.create "Stewie" 50.0 0.5 in
           let gs_updated = Nlh.GameState.update_player gs in
           assert_equal false gs_updated.player_first ~printer:string_of_bool;
           let gs_updated_again = Nlh.GameState.update_player gs_updated in
           assert_equal true gs_updated_again.player_first
             ~printer:string_of_bool );
         ( "update_pot should update pot size with positive value" >:: fun _ ->
           let gs = Nlh.GameState.create "Lois" 25.0 1.0 in
           let updated_gs = Nlh.GameState.update_pot gs 10.5 in
           assert_equal 10.5 updated_gs.pot_size ~printer:string_of_float );
         ( "update_pot should update pot size to zero" >:: fun _ ->
           let gs = Nlh.GameState.create "Brian" 25.0 1.0 in
           let updated_gs = Nlh.GameState.update_pot gs 0.0 in
           assert_equal 0.0 updated_gs.pot_size ~printer:string_of_float );
         ( "update_pot should accept negative values" >:: fun _ ->
           let gs = Nlh.GameState.create "Meg" 25.0 1.0 in
           let updated_gs = Nlh.GameState.update_pot gs (-5.0) in
           assert_equal (-5.0) updated_gs.pot_size ~printer:string_of_float );
         ( "update_player_bankroll should add to player bankroll when \
            bot_cond=false"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Chris" 30.0 1.0 in
           let updated_gs = Nlh.GameState.update_player_bankroll gs false 5.0 in
           assert_equal 35.0 updated_gs.bankroll_player ~printer:string_of_float;
           assert_equal 30.0 updated_gs.bankroll_bot ~printer:string_of_float );
         ( "update_player_bankroll should add to bot bankroll when bot_cond=true"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Joe" 40.0 2.0 in
           let updated_gs = Nlh.GameState.update_player_bankroll gs true 10.0 in
           assert_equal 50.0 updated_gs.bankroll_bot ~printer:string_of_float;
           assert_equal 40.0 updated_gs.bankroll_player ~printer:string_of_float
         );
         ( "update_player_bankroll should handle negative additions" >:: fun _ ->
           let gs = Nlh.GameState.create "Cleveland" 100.0 5.0 in
           let updated_gs =
             Nlh.GameState.update_player_bankroll gs false (-20.0)
           in
           assert_equal 80.0 updated_gs.bankroll_player ~printer:string_of_float
         );
         ( "Ensure that update_pot does not change bankroll or player_first"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Quagmire" 60.0 2.0 in
           let updated_gs = Nlh.GameState.update_pot gs 15.0 in
           assert_equal 60.0 updated_gs.bankroll_bot ~printer:string_of_float;
           assert_equal 60.0 updated_gs.bankroll_player ~printer:string_of_float;
           assert_equal true updated_gs.player_first ~printer:string_of_bool );
         ( "Ensure that update_player_bankroll does not change pot size"
         >:: fun _ ->
           let gs = Nlh.GameState.create "Retep" 75.0 1.5 in
           let updated_gs = Nlh.GameState.update_player_bankroll gs true 25.0 in
           assert_equal 0.0 updated_gs.pot_size ~printer:string_of_float );
         ( "Players should split the pot when there's a tie" >:: fun _ ->
           let open Nlh in
           let gs = GameState.create "TestPlayer" 100.0 1.0 in
           let gs = GameState.update_pot gs 100.0 in
           let player_hole = [ (Ace, Hearts); (King, Spades) ] in
           let bot_hole = [ (Ace, Diamonds); (King, Clubs) ] in
           let board =
             [
               (Two, Diamonds);
               (Four, Hearts);
               (Six, Clubs);
               (Nine, Spades);
               (Queen, Hearts);
             ]
           in
           let p_calc = Hand.calculate_hand board player_hole in
           let b_calc = Hand.calculate_hand board bot_hole in
           let p_hand =
             {
               hand = Hand.get_hand_ranking (fst p_calc);
               strength = snd p_calc;
             }
           in
           let b_hand =
             {
               hand = Hand.get_hand_ranking (fst b_calc);
               strength = snd b_calc;
             }
           in
           assert_equal 0
             (Hand.compare_hands b_hand p_hand)
             ~printer:string_of_int;

           let pot_share = gs.pot_size /. 2. in
           let final_state =
             GameState.update_player_bankroll
               (GameState.update_player_bankroll
                  (GameState.update_pot gs 0.0)
                  false pot_share)
               true pot_share
           in
           assert_equal 150.0 final_state.bankroll_player
             ~printer:string_of_float;
           assert_equal 150.0 final_state.bankroll_bot ~printer:string_of_float
         );
       ]


let buckets_tests =
  "Buckets testing suite"
  >::: [
         ( "Drop removes the first n items from a list" >:: fun _ ->
           assert_equal [ 4; 5 ]
             (drop 3 [ 1; 2; 3; 4; 5 ])
             ~printer:int_list_print;
           assert_equal [ 1; 2 ] (drop 0 [ 1; 2 ]) ~printer:int_list_print;
           assert_equal [] (drop 10 [ 3; 4 ]) ~printer:int_list_print );
         ( "Ranks contains 13 ranks from Ace down to Two" >:: fun _ ->
           assert_equal 13 (List.length ranks) ~printer:string_of_int;
           assert_equal Ace (List.hd ranks) ~printer:rank_to_string;
           assert_equal Two (List.hd (List.rev ranks)) ~printer:rank_to_string
         );
         ( "bucket_list has 169 buckets" >:: fun _ ->
           assert_equal 169 (Array.length bucket_list) ~printer:string_of_int );
         ( "First bucket is AA with two Aces" >:: fun _ ->
           assert_equal "AA" (hand_bucket_of_index 0);
           let c1, c2 = rep_hole_of_index 0 in
           assert_equal Ace (get_rank c1) ~printer:rank_to_string;
           assert_equal Ace (get_rank c2) ~printer:rank_to_string );
         ( "Last bucket should be 32o with Three and Two" >:: fun _ ->
           assert_equal "32o" (hand_bucket_of_index 168);
           let d1, d2 = rep_hole_of_index 168 in
           let rs = [ get_rank d1; get_rank d2 ] in
           assert_bool "contains Three" (List.mem Three rs);
           assert_bool "contains Two" (List.mem Two rs) );
         ( "rep_hole_of_index should reject negative index" >:: fun _ ->
           assert_raises (Invalid_argument "rep_hole_of_index: out of range")
             (fun () -> ignore (rep_hole_of_index (-1))) );
         ( "hand_bucket_of_index should reject index >=169" >:: fun _ ->
           assert_raises (Invalid_argument "hand_bucket_of_index: out of range")
             (fun () -> ignore (hand_bucket_of_index 200)) );
       ]

let solver_tests =
  "Solver JSON-based suite"
  >::: [
         ( "key_of_cards formats suited hands with hi-lo order" >:: fun _ ->
           let key = key_of_cards [ (Queen, Hearts); (King, Hearts) ] in
           assert_equal "KQs" key ~printer:Fun.id );
         ( "key_of_cards formats offsuit hands with hi-lo order" >:: fun _ ->
           let key = key_of_cards [ (Four, Clubs); (Ten, Spades) ] in
           assert_equal "T4o" key ~printer:Fun.id );
         ( "init_ranges loads JSON files correctly" >:: fun _ ->
           init_ranges "../data/test_ip_ranges.json"
             "../data/test_oop_ranges.json";
           let r = Nlh.Solver.get_ranges () in
           assert_equal 0.92
             (Nlh.Solver.StringMap.find "AA" r.ip)
             ~printer:string_of_float;
           assert_equal 0.88
             (Nlh.Solver.StringMap.find "KK" r.ip)
             ~printer:string_of_float;
           assert_equal 0.0
             (Nlh.Solver.StringMap.find "AA" r.oop)
             ~printer:string_of_float;
           assert_equal 0.0
             (Nlh.Solver.StringMap.find "KK" r.oop)
             ~printer:string_of_float );
         ( "output_decision should use the IP table when in position"
         >:: fun _ ->
           init_ranges "../data/test_ip_ranges.json"
             "../data/test_oop_ranges.json";
           let gs = Nlh.GameState.create "Retep" 4000.0 3.0 in
           let decision = output_decision gs [ (Ace, Spades); (Ace, Hearts) ] in
           assert_equal true decision ~printer:string_of_bool );
         ( "output_decision should use the OOP table when out of position"
         >:: fun _ ->
           init_ranges "../data/test_ip_ranges.json"
             "../data/test_oop_ranges.json";
           let gs =
             Nlh.GameState.create "Retep" 4000.0 3.0
             |> Nlh.GameState.update_player
           in
           let decision = output_decision gs [ (Ace, Spades); (Ace, Hearts) ] in
           assert_equal false decision ~printer:string_of_bool );
       ]

let equilibrium_tests =
  "Equilibrium basic testing suite"
  >::: [
         ( "save_eq_to_json and load_eq_from_json should have the same length \
            and the same contents"
         >:: fun _ ->
           let sample = [| [| 1.0; 0.5 |]; [| 0.5; 0.0 |] |] in
           let fn = "../data/test_eq_matrix.json" in
           Nlh.Equilibrium.Equilibrium.save_eq_to_json fn sample;
           let loaded = Nlh.Equilibrium.Equilibrium.load_eq_from_json fn in
           assert_equal (Array.length sample) (Array.length loaded)
             ~printer:string_of_int;
           Array.iteri
             (fun i row ->
               assert_equal
                 (Array.to_list sample.(i))
                 (Array.to_list row)
                 ~cmp:(fun l1 l2 -> l1 = l2)
                 ~printer:(fun lst ->
                   String.concat ";" (List.map string_of_float lst)))
             loaded );
         ( "load_eq_from_json on an invalid JSON should raise an error"
         >:: fun _ ->
           let f = "../data/test_invalid_matrix.json" in
           assert_raises (Failure "Invalid equity matrix file") (fun () ->
               ignore (Nlh.Equilibrium.Equilibrium.load_eq_from_json f)) );
         ( "compute_ranges on real equity matrix returns expected shape and \
            bounds"
         >:: fun _ ->
           let eq = load_eq_from_json "../data/equity_matrix.json" in
           let sb, bb =
             Nlh.Equilibrium.Equilibrium.compute_ranges 0.6 0.4 10. eq
           in
           let n = Array.length bucket_list in
           assert_equal n (Array.length sb) ~printer:string_of_int;
           assert_equal n (Array.length bb) ~printer:string_of_int;
           Array.iter
             (fun x -> assert_bool "sb in [0,1]" (x >= 0.0 && x <= 1.0))
             sb;
           Array.iter
             (fun x -> assert_bool "bb in [0,1]" (x >= 0.0 && x <= 1.0))
             bb );
       ]

(** [with_freq freq f] creates a mock range for pocket aces with frequency
    [freq] and runs [f]. *)
let with_freq freq f =
  let ip_tbl = Nlh.Solver.StringMap.(empty |> add "AA" freq) in
  let oop_tbl = Nlh.Solver.StringMap.empty in
  ranges_ref := Some { ip = ip_tbl; oop = oop_tbl };
  f ()

let qcheck_solver_tests =
  QCheck_ounit.to_ounit2_test
    (Test.make ~name:"output_decision empirical frequency matches lookup"
       ~count:2000
       (QCheck.make ~print:string_of_float
          (Gen.oneofl [ 0.0; 0.25; 0.5; 0.75; 1.0 ]))
       (fun freq ->
         let gs = Nlh.GameState.create "Retep" 5000.0 2.0 in
         let trials = 1000 in
         let pos =
           List.init trials (fun _ ->
               with_freq freq (fun () ->
                   output_decision gs [ (Ace, Spades); (Ace, Hearts) ]))
           |> List.filter Fun.id |> List.length
         in
         let p = float_of_int pos /. float_of_int trials in
         abs_float (p -. freq) < 0.10))

let _ =
  let open OUnit2 in
  run_test_tt_main
    ("PriorityQueue tests"
    >::: [
           card_tests;
           deck_tests;
           qcheck_deck_tests;
           hand_checking_tests;
           hand_helper_tests;
           gameState_tests;
           equity_tests;
           buckets_tests;
           solver_tests;
           equilibrium_tests;
           qcheck_solver_tests;
         ])
