open Card
open Deck
open Hand

(** [equity_exact_debug h1 h2 deck] enumerates all boards between hole pairs
    [h1] and [h2], debug-printing any comparison failures. *)
let equity_exact ?(trials = 10_000) ((h1a, h1b) : card * card)
    ((h2a, h2b) : card * card) (deck : deck) : (float * float) * float =
  Random.self_init ();

  (* convert deck to array for O(1) indexing *)
  let cards = Array.of_list deck in
  let n = Array.length cards in

  let wins1 = ref 0 and wins2 = ref 0 and ties = ref 0 in

  (* sample one random 5-card board [trials] times *)
  for _ = 1 to trials do
    (* pick 5 distinct indices using reservoir sampling trick *)
    let idx = Array.init 5 (fun i -> i) in
    (* placeholder *)
    let seen = Array.make n false in
    for k = 0 to 4 do
      let rec pick () =
        let j = Random.int n in
        if seen.(j) then pick ()
        else (
          seen.(j) <- true;
          idx.(k) <- j)
      in
      pick ()
    done;
    let board =
      [
        cards.(idx.(0));
        cards.(idx.(1));
        cards.(idx.(2));
        cards.(idx.(3));
        cards.(idx.(4));
      ]
    in
    (* evaluate both hands *)
    let r1, s1 = calculate_hand board [ h1a; h1b ] in
    let hand1 = { hand = get_hand_ranking r1; strength = s1 } in
    let r2, s2 = calculate_hand board [ h2a; h2b ] in
    let hand2 = { hand = get_hand_ranking r2; strength = s2 } in
    (* tally outcome *)
    match compare_hands hand1 hand2 with
    | 1 -> incr wins1
    | 0 -> incr ties
    | -1 -> incr wins2
    | _ -> ()
  done;

  let total = !wins1 + !wins2 + !ties in
  if total = 0 then ((0.0, 0.0), 0.0)
  else
    let tf = float_of_int total in
    ((float !wins1 /. tf, float !wins2 /. tf), float !ties /. tf)
(* let equity_exact ((h1a, h1b) : card * card) ((h2a, h2b) : card * card) (deck
   : deck) : (float * float) * float = let cards = Array.of_list deck in let n =
   Array.length cards in let wins1 = ref 0 and wins2 = ref 0 and ties = ref 0 in

   for i = 0 to n - 5 do for j = i + 1 to n - 4 do for k = j + 1 to n - 3 do for
   l = k + 1 to n - 2 do for m = l + 1 to n - 1 do let board = [ cards.(i);
   cards.(j); cards.(k); cards.(l); cards.(m) ] in let r1, s1 = calculate_hand
   board [ h1a; h1b ] in let hand1 = { hand = get_hand_ranking r1; strength = s1
   } in let r2, s2 = calculate_hand board [ h2a; h2b ] in let hand2 = { hand =
   get_hand_ranking r2; strength = s2 } in match compare_hands hand1 hand2 with
   | 1 -> incr wins1 | 0 -> incr ties | -1 -> incr wins2 | _ -> () done done
   done done done;

   let total = !wins1 + !wins2 + !ties in if total = 0 then ((0.0, 0.0), 0.0)
   else let tf = float_of_int total in let w1 = float_of_int !wins1 /. tf in let
   w2 = float_of_int !wins2 /. tf in let t = float_of_int !ties /. tf in ((w1,
   w2), t) *)
