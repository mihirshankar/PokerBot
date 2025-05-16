open Card

type handRanking =
  | HighCard
  | OnePair
  | TwoPair
  | ThreeKind
  | Straight
  | Flush
  | FullHouse
  | FourKind
  | StraightFlush
  | RoyalFlush

type hand = {
  hand : handRanking;
  strength : int list;
}
(* AF: A value of type [hand] represents a ranked poker hand. The [hand] field
   indicates the classification of the hand (e.g., FullHouse, Flush). The
   [strength] field is a list of integers (2 to 14) representing card ranks used
   to compare two hands of the same ranking. The list is ordered from most
   significant to least significant tie-breaker. For example, a Three of a Kind
   with three 10s, a King, and an Eight would be represented as {hand =
   ThreeKind; strength = [10; 13; 8]}.

   RI: For any value [h] of type [hand], all elements in [h.strength] must be
   integers in the range 2 through 14, corresponding to valid poker card ranks.
   The length and structure of [strength] must be consistent with the hand
   classification: HighCard and Flush require 5 descending ranks; OnePair
   requires a pair rank followed by 3 kickers; TwoPair requires 2 pair ranks
   followed by a kicker; ThreeKind requires a triplet and 2 kickers; Straight
   and StraightFlush require a single high card rank; FullHouse requires a
   triple and a pair; FourKind requires a quadruplet and a kicker; RoyalFlush is
   represented by [14] (Ace-high only). *)

let get_hand h = h.hand
let get_strength h = h.strength

let get_hand_ranking = function
  | 0 -> HighCard
  | 1 -> OnePair
  | 2 -> TwoPair
  | 3 -> ThreeKind
  | 4 -> Straight
  | 5 -> Flush
  | 6 -> FullHouse
  | 7 -> FourKind
  | 8 -> StraightFlush
  | 9 -> RoyalFlush
  | _ -> failwith "Invalid ranking value"

let string_of_hand_ranking ranking =
  let hands =
    [
      "HIGH CARD";
      "ONE PAIR";
      "TWO PAIR";
      "THREE OF A KIND";
      "STRAIGHT";
      "FLUSH";
      "FULL HOUSE";
      "FOUR OF A KIND";
      "STRAIGHT FLUSH";
      "ROYAL FLUSH";
      "STRAIGHT FLUSH";
    ]
  in
  let i =
    match ranking with
    | HighCard -> 0
    | OnePair -> 1
    | TwoPair -> 2
    | ThreeKind -> 3
    | Straight -> 4
    | Flush -> 5
    | FullHouse -> 6
    | FourKind -> 7
    | StraightFlush -> 8
    | RoyalFlush -> 9
  in
  List.nth hands i

let rec take n lst =
  if n <= 0 then []
  else
    match lst with
    | [] -> []
    | h :: t -> h :: take (n - 1) t

let rec find_pair r =
  match r with
  | [] -> None
  | x :: y :: t when x = y -> Some (x, t)
  | _ :: t -> find_pair t

let sort_ranks total =
  let ranks = List.map rank_value total in
  let ranks = List.sort Int.compare ranks in
  List.rev ranks

let compare_hands h1 h2 =
  if h1.hand < h2.hand then -1
  else if h1.hand > h2.hand then 1
  else
    let rec compare_strength s1 s2 =
      match (s1, s2) with
      | [], [] -> 0
      | h1 :: t1, h2 :: t2 ->
          if h1 < h2 then -1 else if h1 > h2 then 1 else compare_strength t1 t2
      | _ -> failwith "Lists in incorrect format"
    in
    compare_strength h1.strength h2.strength

let check_high_card total =
  let sorted_ranks = sort_ranks total in
  if List.length sorted_ranks >= 5 then Some (take 5 sorted_ranks) else None

let check_one_pair total =
  let sorted =
    total |> List.map rank_value |> List.sort Int.compare |> List.rev
  in
  let rec find_pair_rank = function
    | x :: y :: _ when x = y -> Some x
    | _ :: t -> find_pair_rank t
    | [] -> None
  in
  match find_pair_rank sorted with
  | None -> None
  | Some p ->
      let rec remove_n v n = function
        | [] -> []
        | x :: xs when x = v && n > 0 -> remove_n v (n - 1) xs
        | x :: xs -> x :: remove_n v n xs
      in
      let leftovers = remove_n p 2 sorted in
      let kickers = take 3 leftovers in
      Some (p :: kickers)

let check_two_pair total =
  let sorted_ranks = sort_ranks total in
  let rec aux = function
    | x :: y :: t when x = y -> (
        match find_pair t with
        | Some (pair2, t2) ->
            let kicker =
              match t2 with
              | k :: _ -> k
              | [] -> 0
            in
            Some [ x; pair2; kicker ]
        | None -> None)
    | _ :: t -> aux t
    | [] -> None
  in
  aux sorted_ranks

let check_three_kind total =
  let sorted =
    total |> List.map rank_value |> List.sort Int.compare |> List.rev
  in
  let rec find_triple = function
    | x :: y :: z :: _ when x = y && y = z -> Some x
    | _ :: t -> find_triple t
    | [] -> None
  in
  match find_triple sorted with
  | None -> None
  | Some triple_rank ->
      let rec remove_n v n = function
        | [] -> []
        | x :: xs when x = v && n > 0 -> remove_n v (n - 1) xs
        | x :: xs -> x :: remove_n v n xs
      in
      let leftovers = remove_n triple_rank 3 sorted in
      let kickers =
        match leftovers with
        | k1 :: k2 :: _ -> [ k1; k2 ]
        | k1 :: [] -> [ k1 ]
        | [] -> []
      in
      Some (triple_rank :: kickers)

let check_straight total =
  let ranks = List.map rank_value total in
  let ranks =
    if List.exists (fun x -> x = 14) ranks then 1 :: ranks else ranks
  in
  let sorted_ranks =
    List.sort (fun a b -> Int.compare b a) (List.sort_uniq Int.compare ranks)
  in
  let rec find_straight r =
    match r with
    | a :: b :: c :: d :: e :: t ->
        if a = b + 1 && b = c + 1 && c = d + 1 && d = e + 1 then Some [ a ]
        else find_straight (b :: c :: d :: e :: t)
    | _ -> None
  in
  find_straight sorted_ranks

let check_flush total =
  let suit_groups =
    List.fold_left
      (fun acc card ->
        let s = get_suit card in
        let group =
          match List.assoc_opt s acc with
          | Some cs -> card :: cs
          | None -> [ card ]
        in
        (s, group) :: List.remove_assoc s acc)
      [] total
  in
  match List.find_opt (fun (_s, cs) -> List.length cs >= 5) suit_groups with
  | None -> None
  | Some (_s, cs) ->
      let ranks =
        cs |> List.map rank_value |> List.sort Int.compare |> List.rev |> take 5
      in
      Some ranks

let check_full_house total =
  let sorted =
    total |> List.map rank_value |> List.sort Int.compare |> List.rev
  in
  let rec find_triple = function
    | x :: y :: z :: _ when x = y && y = z -> Some x
    | _ :: t -> find_triple t
    | [] -> None
  in
  match find_triple sorted with
  | None -> None
  | Some triple_rank -> (
      let rec remove_n n = function
        | [] -> []
        | x :: xs when x = triple_rank && n > 0 -> remove_n (n - 1) xs
        | x :: xs -> x :: remove_n n xs
      in
      let leftovers = remove_n 3 sorted in
      let rec find_pair_in = function
        | a :: b :: _ when a = b -> Some a
        | _ :: t -> find_pair_in t
        | [] -> None
      in
      match find_pair_in leftovers with
      | Some pair_rank -> Some [ triple_rank; pair_rank ]
      | None -> None)

let check_four_kind total =
  let sorted =
    total |> List.map rank_value |> List.sort Int.compare |> List.rev
  in

  let rec find_quad = function
    | x :: y :: z :: w :: _ when x = y && y = z && z = w -> Some x
    | _ :: t -> find_quad t
    | [] -> None
  in

  match find_quad sorted with
  | None -> None
  | Some quad_rank -> (
      let kicker_candidates = sorted |> List.filter (fun v -> v <> quad_rank) in
      match kicker_candidates with
      | k :: _ -> Some [ quad_rank; k ]
      | [] -> Some [ quad_rank ])

let check_straight_flush total =
  let suit_groups =
    List.fold_left
      (fun acc card ->
        let s = get_suit card in
        let group =
          match List.assoc_opt s acc with
          | Some cs -> card :: cs
          | None -> [ card ]
        in
        (s, group) :: List.remove_assoc s acc)
      [] total
  in
  let rec find_sf = function
    | (_s, cs) :: t when List.length cs >= 5 -> (
        match check_straight cs with
        | Some strength -> Some strength
        | None -> find_sf t)
    | _ :: t -> find_sf t
    | [] -> None
  in
  find_sf suit_groups

let check_royal_flush total =
  match check_straight_flush total with
  | Some [ 14 ] -> Some [ 14 ]
  | _ -> None

let calculate_hand board hole =
  let total = board @ hole in
  let functions =
    [
      check_royal_flush;
      check_straight_flush;
      check_four_kind;
      check_full_house;
      check_flush;
      check_straight;
      check_three_kind;
      check_two_pair;
      check_one_pair;
      check_high_card;
    ]
  in
  let rec check_functions funcs =
    match funcs with
    | [] -> failwith "No valid hand"
    | f :: t -> (
        match f total with
        | None -> check_functions t
        | Some strength -> (List.length funcs - 1, strength))
  in
  check_functions functions
