(* lib/equilibrium.ml *)

open Card
open Deck
open Equity
open Printf
open Random

(* ────────────────────────────────────────────────────────── *)
(* 1.  Hand-class grid (169 entries)                          *)
(* ────────────────────────────────────────────────────────── *)

type hand_class =
  | Pair of rank
  | Suited of rank * rank (* (high , low) *)
  | Offs of rank * rank (* (high , low) *)

let ranks =
  [
    Ace; King; Queen; Jack; Ten; Nine; Eight; Seven; Six; Five; Four; Three; Two;
  ]

let classes =
  List.concat
    (List.mapi
       (fun i ra ->
         List.mapi
           (fun j rb ->
             if i = j then Pair ra
             else if j < i then Suited (ra, rb) (* high first *)
             else Offs (ra, rb)) (* high first *)
           ranks)
       ranks)

let nb = 169

let labels =
  Array.of_list
    (List.map
       (function
         | Pair r -> rank_to_string r ^ rank_to_string r
         | Suited (a, b) -> rank_to_string a ^ rank_to_string b ^ "s"
         | Offs (a, b) -> rank_to_string a ^ rank_to_string b ^ "o")
       classes)

let rep_hole = function
  | Pair r -> ((r, Spades), (r, Hearts))
  | Suited (a, b) -> ((a, Spades), (b, Spades))
  | Offs (a, b) -> ((a, Spades), (b, Clubs))

(* ────────────────────────────────────────────────────────── *)
(* 2.  Lazy equity cache  (10 000 trials per unseen pair)     *)
(* ────────────────────────────────────────────────────────── *)

module EqKey = struct
  type t = int * int

  let hash (a, b) = a lxor (b lsl 9)
  let equal = ( = )
end

module Cache = Hashtbl.Make (EqKey)

let eq_cache : ((float * float) * float) Cache.t = Cache.create 3000
let eq_counter = ref 0

let equity_cls i j =
  match Cache.find_opt eq_cache (i, j) with
  | Some v -> v
  | None ->
      incr eq_counter;
      let h_i = rep_hole (List.nth classes i)
      and h_j = rep_hole (List.nth classes j) in
      let deck =
        Deck.create ()
        |> List.filter (fun c ->
               c <> fst h_i && c <> snd h_i && c <> fst h_j && c <> snd h_j)
      in
      let ev = equity_exact ~trials:10_000 h_i h_j deck in
      Cache.add eq_cache (i, j) ev;
      ev

(* ────────────────────────────────────────────────────────── *)
(* 3.  CFR⁺ node structure                                    *)
(* ────────────────────────────────────────────────────────── *)

type node = {
  mutable r : float array;
  mutable s : float array;
  mutable sum : float array;
}

let make_node () = { r = [| 0.; 0. |]; s = [| 0.5; 0.5 |]; sum = [| 0.; 0. |] }
let oop_nodes = Array.init nb (fun _ -> make_node ()) (* opener / SB *)
let ip_nodes = Array.init nb (fun _ -> make_node ()) (* caller / BB *)

let regret_match n =
  let p0 = max 0. n.r.(0) and p1 = max 0. n.r.(1) in
  let d = p0 +. p1 in
  if d = 0. then (
    n.s.(0) <- 0.5;
    n.s.(1) <- 0.5)
  else (
    n.s.(0) <- p0 /. d;
    n.s.(1) <- p1 /. d)

let accumulate n =
  n.sum.(0) <- n.sum.(0) +. n.s.(0);
  n.sum.(1) <- n.sum.(1) +. n.s.(1)

(* ────────────────────────────────────────────────────────── *)
(* 4.  One CFR⁺ outcome-sampling iteration                    *)
(* ────────────────────────────────────────────────────────── *)

let mccfr_iter () =
  (* sample opener class *)
  let i = Random.int nb in
  let sb = oop_nodes.(i) in
  regret_match sb;
  let push = Random.float 1. < sb.s.(0) in

  (* utilities measured relative to stacks BEFORE blinds; SB posts 0.5, BB posts
     1.0 *)
  let util_push, util_fold =
    if not push then (-0.5, -0.5) (* SB loses his small blind *)
    else
      (* sample one caller class *)
      let j = Random.int nb in
      let bb = ip_nodes.(j) in
      regret_match bb;
      let call = Random.float 1. < bb.s.(0) in

      (* showdown equity *)
      let (wSB, _), _ = equity_cls i j in

      (* caller utilities *)
      let util_call_ip = -.((1.5 *. wSB) -. 1.) and util_muck_ip = 0.5 in
      let ev_ip = (bb.s.(0) *. util_call_ip) +. (bb.s.(1) *. util_muck_ip) in
      bb.r.(0) <- bb.r.(0) +. (util_call_ip -. ev_ip);
      bb.r.(1) <- bb.r.(1) +. (util_muck_ip -. ev_ip);
      accumulate bb;

      (* opener utilities *)
      let util_call_sb = (1.5 *. wSB) -. 1. and util_muck_sb = 1.0 in
      let util_push_sb = if call then util_call_sb else util_muck_sb in
      (util_push_sb, -0.5)
  in
  (* update opener regrets *)
  let ev_sb = (sb.s.(0) *. util_push) +. (sb.s.(1) *. util_fold) in
  sb.r.(0) <- sb.r.(0) +. (util_push -. ev_sb);
  sb.r.(1) <- sb.r.(1) +. (util_fold -. ev_sb);
  accumulate sb

(* ────────────────────────────────────────────────────────── *)
(* 5.  Exploitability (average positive regret)               *)
(* ────────────────────────────────────────────────────────── *)

let exploit () =
  let pos n = max 0. n.r.(0) +. max 0. n.r.(1) in
  let tot =
    Array.fold_left (fun a n -> a +. pos n) 0. oop_nodes
    +. Array.fold_left (fun a n -> a +. pos n) 0. ip_nodes
  in
  tot /. float_of_int (2 * nb)

(* ────────────────────────────────────────────────────────── *)
(* 6.  Public solver entrance                                 *)
(* ────────────────────────────────────────────────────────── *)

let solve_ranges ?(iters = 100_000) ?(eps = 0.01) () =
  self_init ();

  for t = 1 to iters do
    mccfr_iter ();
    if t mod 1_000 = 0 then
      printf "iter %6d   cache %5d   exploit %.4f\n%!" t !eq_counter
        (exploit ());
    if t mod 5_000 = 0 && exploit () <= eps then (
      printf ">>> converged at iter %d  exploit %.4f\n%!" t (exploit ());
      raise Exit)
  done;

  (* build frequency arrays *)
  let oop =
    Array.init nb (fun i ->
        let n = oop_nodes.(i) in
        n.sum.(0) /. max 1e-9 (n.sum.(0) +. n.sum.(1)))
  in
  let ip =
    Array.init nb (fun i ->
        let n = ip_nodes.(i) in
        n.sum.(0) /. max 1e-9 (n.sum.(0) +. n.sum.(1)))
  in
  (oop, ip)
