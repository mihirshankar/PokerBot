open Card

(* drop n items from a list *)
let rec drop n lst =
  if n <= 0 then lst
  else
    match lst with
    | [] -> []
    | _ :: tl -> drop (n - 1) tl

(* Ranks from Ace down to Two *)
let ranks =
  [
    Ace; King; Queen; Jack; Ten; Nine; Eight; Seven; Six; Five; Four; Three; Two;
  ]

(* Build 169 hand buckets: 13 pairs, 78 suited, 78 offsuit *)
let bucket_list : ((card * card) * string) array =
  let pairs =
    List.map
      (fun r ->
        let hole = ((r, Spades), (r, Hearts)) in
        let name = rank_to_string r ^ rank_to_string r in
        (hole, name))
      ranks
  in
  let suited =
    List.concat
      (List.mapi
         (fun i r1 ->
           List.map
             (fun r2 ->
               let hole = ((r1, Spades), (r2, Spades)) in
               let name = rank_to_string r1 ^ rank_to_string r2 ^ "s" in
               (hole, name))
             (drop (i + 1) ranks))
         ranks)
  in
  let offsuit =
    List.concat
      (List.mapi
         (fun i r1 ->
           List.map
             (fun r2 ->
               let hole = ((r1, Spades), (r2, Hearts)) in
               let name = rank_to_string r1 ^ rank_to_string r2 ^ "o" in
               (hole, name))
             (drop (i + 1) ranks))
         ranks)
  in
  Array.of_list (pairs @ suited @ offsuit)

let rep_hole_of_index i =
  if i < 0 || i >= Array.length bucket_list then
    invalid_arg "rep_hole_of_index: out of range"
  else fst bucket_list.(i)

let hand_bucket_of_index i =
  if i < 0 || i >= Array.length bucket_list then
    invalid_arg "hand_bucket_of_index: out of range"
  else snd bucket_list.(i)
