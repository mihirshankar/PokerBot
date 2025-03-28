open Card

type hand =
  | HighCard
  | OnePair
  | ThreeKind
  | Straight
  | Flush
  | FullHouse
  | FourKind
  | StraightFlush
  | RoyalFlush

let hands =
  [
    "ROYAL FLUSH";
    "STRAIGHT FLUSH";
    "FOUR OF A KIND";
    "FULL HOUSE";
    "FLUSH";
    "STRAIGHT";
    "THREE OF A KIND";
    "TWO PAIR";
    "ONE PAIR";
    "HIGH CARD";
  ]

type t = {
  hand : hand;
  strength : int list;
}

let get_hand h = h.hand
let get_strength h = h.strength

let rec take n lst =
  if n <= 0 then []
  else
    match lst with
    | [] -> []
    | x :: xs -> x :: take (n - 1) xs

let rec find_pair r =
  match r with
  | [] -> None
  | x :: y :: rest when x = y -> Some (x, rest)
  | _ :: rest -> find_pair rest

let compare h1 h2 =
  if h1.hand < h2.hand then -1
  else if h1.hand > h2.hand then 1
  else
    let rec compare_strength s1 s2 =
      match (s1, s2) with
      | [], [] -> 0
      | h1 :: t1, h2 :: t2 ->
          if h1 < h2 then -1 else if h1 > h2 then 1 else compare_strength t1 t2
      | _ -> failwith "Inconsistent strength lists"
    in
    compare_strength h1.strength h2.strength

let check_high_card total =
  let ranks = List.map rank_value total in
  let ranks = List.sort Int.compare ranks in
  if List.length ranks >= 5 then Some (List.rev (take 5 ranks)) else None

let check_one_pair total =
  let ranks = List.map rank_value total in
  let sorted_ranks = List.sort Int.compare ranks in
  match find_pair sorted_ranks with
  | Some (pair, rest) -> Some (pair :: take 3 (List.rev rest))
  | None -> None

let check_two_pair total =
  let ranks = List.map rank_value total in
  let sorted_ranks = List.sort Int.compare ranks in
  let rec find_two_pairs r =
    match r with
    | [] -> None
    | x :: y :: rest when x = y -> (
        match find_pair rest with
        | Some (pair2, rest2) -> Some ([ x; pair2 ] @ take 1 (List.rev rest2))
        | None -> None)
    | _ :: rest -> find_two_pairs rest
  in
  match find_two_pairs sorted_ranks with
  | Some pairs -> Some pairs
  | None -> None

let check_three_kind total =
  let ranks = List.map rank_value total in
  let sorted_ranks = List.sort Int.compare ranks in
  let rec find_triple r =
    match r with
    | [] -> None
    | x :: y :: z :: rest when x = y && y = z -> Some (x, rest)
    | _ :: rest -> find_triple rest
  in
  match find_triple sorted_ranks with
  | Some (triple, rest) -> Some (triple :: take 2 (List.rev rest))
  | None -> None

let check_straight total =
  let ranks = List.map rank_value total in
  let ranks = List.sort Int.compare (List.sort_uniq Int.compare ranks) in
  if List.length ranks >= 5 then
    let rec find_straight r =
      match r with
      | [] -> None
      | x :: xs when List.exists (fun y -> y = x + 1) xs -> Some [ x ]
      | _ :: rest -> find_straight rest
    in
    find_straight ranks
  else None

let check_flush total =
  let grouped_by_suit =
    List.fold_left
      (fun acc card ->
        let suit = get_suit card in
        let rank = rank_value card in
        match List.assoc_opt suit acc with
        | Some ranks -> (suit, rank :: ranks) :: List.remove_assoc suit acc
        | None -> (suit, [ rank ]) :: acc)
      [] total
  in

  let find_flush =
    List.fold_left
      (fun acc (suit, ranks) ->
        if List.length ranks >= 5 then
          let sorted_ranks =
            List.sort Int.compare ranks |> List.rev |> take 5
          in
          Some sorted_ranks
        else acc)
      None grouped_by_suit
  in

  find_flush

let check_full_house total =
  let ranks = List.map rank_value total in
  let sorted_ranks = List.sort Int.compare ranks in
  let rec find_full_house r =
    match r with
    | [] -> None
    | x :: y :: z :: rest when x = y && y = z ->
        Some ([ x; x ] @ take 3 (List.rev rest))
    | _ :: rest -> find_full_house rest
  in
  find_full_house sorted_ranks

let check_four_kind total =
  let ranks = List.map rank_value total in
  let sorted_ranks = List.sort Int.compare ranks in
  let rec find_four_kind r =
    match r with
    | [] -> None
    | x :: y :: z :: w :: rest when x = y && y = z && z = w -> Some (x, rest)
    | _ :: rest -> find_four_kind rest
  in
  match find_four_kind sorted_ranks with
  | Some (four_kind, rest) -> Some ([ four_kind ] @ take 1 (List.rev rest))
  | None -> None

let check_straight_flush total =
  let flush = check_flush total in
  match flush with
  | Some _ -> check_straight total
  | None -> None

let check_royal_flush total =
  let flush = check_flush total in
  match flush with
  | Some _ -> check_straight total
  | None -> None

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
    | [] -> failwith "No valid hand found"
    | f :: rest -> (
        match f total with
        | None -> check_functions rest
        | Some strength -> (List.length funcs - 1, strength))
  in
  check_functions functions
