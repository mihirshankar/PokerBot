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
    let sorted_ranks = sort_ranks total in
    match find_pair sorted_ranks with
    | Some (pair, t) -> Some (pair :: take 3 t)
    | None -> None

  let check_two_pair total =
    let sorted_ranks = sort_ranks total in
    let rec find_two_pairs r =
      match r with
      | [] -> None
      | x :: y :: t when x = y -> (
          match find_pair t with
          | Some (pair2, t2) -> Some ([ x; pair2 ] @ take 1 (List.rev t2))
          | None -> None)
      | _ :: t -> find_two_pairs t
    in
    match find_two_pairs sorted_ranks with
    | Some pairs -> Some pairs
    | None -> None

  let check_three_kind total =
    let sorted_ranks = sort_ranks total in
    let rec find_triple r =
      match r with
      | [] -> None
      | x :: y :: z :: t when x = y && y = z -> Some (x, t)
      | _ :: t -> find_triple t
    in
    match find_triple sorted_ranks with
    | Some (triple, t) -> Some (triple :: take 2 t)
    | None -> None

  let check_straight total =
    let ranks = List.map rank_value total in
    let ranks =
      if List.exists (fun x -> x = 14) ranks then 1 :: ranks
      else ranks (*handle the low ace*)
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
    let sorted_ranks = sort_ranks total in
    let rec find_triple r =
      match r with
      | x :: y :: z :: t when x = y && y = z -> Some (x, t)
      | _ :: t -> find_triple t
      | [] -> None
    in
    match find_triple sorted_ranks with
    | Some (triple, remaining) -> (
        match find_pair remaining with
        | Some (pair, _) -> Some [ triple; pair ]
        | None -> None)
    | None -> None

  let check_four_kind total =
    let ranks = List.map rank_value total in
    let sorted_ranks = List.sort (fun a b -> Int.compare b a) ranks in
    let rec find_four_kind r =
      match r with
      | x :: y :: z :: w :: t when x = y && y = z && z = w -> Some (x, t)
      | _ :: t -> find_four_kind t
      | [] -> None
    in
    match find_four_kind sorted_ranks with
    | Some (four_kind, t) -> Some (four_kind :: take 1 t)
    | None -> None

  let check_straight_flush total =
    match check_flush total with
    | Some flush_ranks ->
        let flush_cards =
          List.filter (fun card -> List.mem (rank_value card) flush_ranks) total
        in
        check_straight flush_cards
    | None -> None

  let check_royal_flush total =
    match check_flush total with
    | Some ranks ->
        let broadway = [ 14; 13; 12; 11; 10 ] in
        if List.for_all (fun v -> List.mem v ranks) broadway then Some [ 14 ]
        else None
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
      | [] -> failwith "No valid hand"
      | f :: t -> (
          match f total with
          | None -> check_functions t
          | Some strength -> (List.length funcs - 1, strength))
    in
    check_functions functions
