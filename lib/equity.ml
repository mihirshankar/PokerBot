open Card
open Deck
open Hand

(** [equity_exact_debug h1 h2 deck] enumerates all boards between hole pairs
    [h1] and [h2], debug-printing any comparison failures. *)
let equity_exact ((h1a, h1b) : card * card) ((h2a, h2b) : card * card)
    (deck : deck) : (float * float) * float =
  let cards = Array.of_list deck in
  let n = Array.length cards in
  let wins1 = ref 0 and wins2 = ref 0 and ties = ref 0 in

  (* Enumerate all 5-card boards: C(n,5) combinations *)
  for i = 0 to n - 5 do
    for j = i + 1 to n - 4 do
      for k = j + 1 to n - 3 do
        for l = k + 1 to n - 2 do
          for m = l + 1 to n - 1 do
            let board =
              [ cards.(i); cards.(j); cards.(k); cards.(l); cards.(m) ]
            in
            (* Evaluate hero *)
            let r1, s1 = calculate_hand board [ h1a; h1b ] in
            let hand1 = { hand = get_hand_ranking r1; strength = s1 } in
            (* Evaluate villain *)
            let r2, s2 = calculate_hand board [ h2a; h2b ] in
            let hand2 = { hand = get_hand_ranking r2; strength = s2 } in
            (* Compare outcomes *)
            match compare_hands hand1 hand2 with
            | 1 -> incr wins1
            | 0 -> incr ties
            | -1 -> incr wins2
            | _ -> ()
          done
        done
      done
    done
  done;

  let total = !wins1 + !wins2 + !ties in
  if total = 0 then ((0.0, 0.0), 0.0)
  else
    let tf = float_of_int total in
    let w1 = float_of_int !wins1 /. tf in
    let w2 = float_of_int !wins2 /. tf in
    let t = float_of_int !ties /. tf in
    ((w1, w2), t)
