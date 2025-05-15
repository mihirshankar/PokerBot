open Card

(* ------------------------------------------------------------ *)
(* 1. 13×13 hand-class grid                                     *)
(* ------------------------------------------------------------ *)

type hand_class =
  | Pair of rank
  | Suited of rank * rank (* r1 > r2 *)
  | Offs of rank * rank (* r1 > r2 *)

(* canonical order: row = first rank (Ace..Two), col = second rank *)
let ranks =
  [
    Ace; King; Queen; Jack; Ten; Nine; Eight; Seven; Six; Five; Four; Three; Two;
  ]

let classes : hand_class list =
  List.concat
    (List.mapi
       (fun i ra ->
         List.mapi
           (fun j rb ->
             if i = j then Pair ra
             else if j < i then Suited (rb, ra)
             else Offs (ra, rb))
           ranks)
       ranks)

let index_of_class =
  let tbl = Hashtbl.create 200 in
  List.iteri (fun i c -> Hashtbl.add tbl c i) classes;
  fun c -> Hashtbl.find tbl c

(* ------------------------------------------------------------ *)
(* 2.  Fixed representative hole-cards for each class            *)
(* ------------------------------------------------------------ *)

let rep_hole_of_class = function
  | Pair r -> ((r, Spades), (r, Hearts))
  | Suited (r1, r2) -> ((r1, Spades), (r2, Spades))
  | Offs (r1, r2) -> ((r1, Spades), (r2, Clubs))

(* ------------------------------------------------------------ *)
(* 3.  Stub range generation                                    *)
(* ------------------------------------------------------------ *)

(* Returns two arrays [|169|] with push (OOP) and call (IP) frequencies *)
let generate_stub_ranges () : float array * float array =
  Random.self_init ();
  let oop = Array.init 169 (fun _ -> Random.float 1.) in
  let ip = Array.init 169 (fun _ -> Random.float 1.) in
  (oop, ip)

(* ------------------------------------------------------------ *)
(* 4.  Helpers for runner                                       *)
(* ------------------------------------------------------------ *)

let label_of_class = function
  | Pair r -> Printf.sprintf "%s%s" (rank_to_string r) (rank_to_string r)
  | Suited (r1, r2) ->
      Printf.sprintf "%s%ss" (rank_to_string r1) (rank_to_string r2)
  | Offs (r1, r2) ->
      Printf.sprintf "%s%so" (rank_to_string r1) (rank_to_string r2)

let labels = Array.of_list (List.map label_of_class classes)
