(* bin/equilibrium_stub_runner.ml *)

open Nlh.Equilibrium
open Printf
open Sys

(* ------------------------------------------------------------------ *)
(* writers                                                             *)
(* ------------------------------------------------------------------ *)

let write_json ~filename arr =
  let oc = open_out filename in
  output_string oc "{\n";
  Array.iteri
    (fun i freq ->
      fprintf oc "  \"%s\": %.4f%s\n" labels.(i) freq
        (if i = Array.length arr - 1 then "" else ","))
    arr;
  output_string oc "}\n";
  close_out oc

(* NEW: no-spaces, no-braces, one-line *)
let write_plain ~filename arr =
  let oc = open_out filename in
  Array.iteri
    (fun i freq ->
      fprintf oc "%s:%.4f%s" labels.(i) freq
        (if i = Array.length arr - 1 then "" else ","))
    arr;
  close_out oc

(* ------------------------------------------------------------------ *)
(* main                                                                *)
(* ------------------------------------------------------------------ *)

let () =
  let oop, ip = solve_ranges ~iters:100_000 ~eps:0.01 () in

  (* JSON (quoted keys, pretty) *)
  write_json ~filename:"data/oop_ranges.json" oop;
  write_json ~filename:"data/ip_ranges.json" ip;

  (* Plain text: single line, no spaces/braces *)
  write_plain ~filename:"data/oop_ranges.txt" oop;
  write_plain ~filename:"data/ip_ranges.txt" ip;

  printf "Ranges written to data/ as .json (pretty) and .txt (compact)\n"
