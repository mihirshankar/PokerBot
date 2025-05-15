open Nlh.Card
open Nlh.Deck
open Nlh.Hand
open Nlh.Equity

let print_hand board hole name =
  let cards_str = board |> List.map to_string |> String.concat ", " in
  let r_idx, str_list = calculate_hand board [ fst hole; snd hole ] in
  let ranking = string_of_hand_ranking (get_hand_ranking r_idx) in
  let strengths = str_list |> List.map string_of_int |> String.concat ";" in
  Printf.printf "%s on [%s]: %s [%s]\n" name cards_str ranking strengths

let () =
  let h1 = ((Ace, Spades), (Ace, Hearts)) in
  let h2 = ((Jack, Spades), (Jack, Hearts)) in

  (* Build and prune deck *)
  let deck0 = create () in
  let deck_pruned =
    List.filter
      (fun c -> c <> fst h1 && c <> snd h1 && c <> fst h2 && c <> snd h2)
      deck0
  in

  (* Generate 3 legal boards by sampling without replacement *)
  let rec sample k acc d =
    if k = 0 then List.rev acc
    else
      let hand5, rest = draw d 5 in
      sample (k - 1) (hand5 :: acc) rest
  in
  let boards = sample 3 [] deck_pruned in

  (* Test each generated board *)
  List.iteri
    (fun i board ->
      print_hand board h1 (Printf.sprintf "AA evaluation #%d" (i + 1));
      print_hand board h2 (Printf.sprintf "JJ evaluation #%d" (i + 1));
      let h1t =
        let r, s = calculate_hand board [ fst h1; snd h1 ] in
        { hand = get_hand_ranking r; strength = s }
      in
      let h2t =
        let r, s = calculate_hand board [ fst h2; snd h2 ] in
        { hand = get_hand_ranking r; strength = s }
      in
      (* Compare to ensure compare_hands never fails *)
      let _ = compare_hands h1t h2t in
      Printf.printf "Comparison OK on board #%d\n\n" (i + 1))
    boards;

  (* Finally, test equity_exact for AA vs JJ *)
  let eq = equity_exact h1 h2 deck_pruned in
  Printf.printf "Equity_exact AA vs JJ = %.6f\n" eq
