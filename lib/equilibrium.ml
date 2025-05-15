open Card
open Deck
open Hand
open Equity
open Buckets
open Yojson.Basic

module Equilibrium = struct
  let num_hands = Array.length bucket_list

  (* Build the Monte Carlo equity matrix with progress logging *)
  let compute_equity_matrix () : float array array =
    Printf.eprintf "Initializing equity matrix for %d hand buckets...\n%!"
      num_hands;
    let start_time = Unix.gettimeofday () in
    let matrix =
      Array.init num_hands (fun i ->
          (* Log every row to track progress *)
          let now = Unix.gettimeofday () in
          let elapsed = now -. start_time in
          let pct = float_of_int i /. float_of_int num_hands *. 100.0 in
          Printf.eprintf "[Equity] Row %d/%d (%.1f%%) - elapsed: %.1fs\n%!"
            (i + 1) num_hands pct elapsed;
          Array.init num_hands (fun j ->
              let h1 = rep_hole_of_index i in
              let h2 = rep_hole_of_index j in
              let deck0 = create () in
              let deck1 =
                List.filter
                  (fun c ->
                    c <> fst h1 && c <> snd h1 && c <> fst h2 && c <> snd h2)
                  deck0
              in
              let (w1, w2), tie = equity_exact ~trials:10000 h1 h2 deck1 in
              let total = w1 +. w2 +. tie in
              if total > 0.0 then (w1 +. (tie /. 2.0)) /. total else 0.5))
    in
    Printf.eprintf "Equity matrix completed.\n%!";
    matrix

  let save_equity_matrix_to_json file mat =
    let json_rows =
      mat
      |> Array.map (fun row ->
             `List (Array.to_list (Array.map (fun x -> `Float x) row)))
      |> Array.to_list
    in
    `List json_rows |> Yojson.Basic.to_file file

  let load_equity_matrix_from_json file =
    match Yojson.Basic.from_file file with
    | `List rows ->
        rows
        |> List.map (function
             | `List cols ->
                 cols
                 |> List.map (function
                      | `Float x -> x
                      | _ -> failwith "Invalid equity matrix element")
                 |> Array.of_list
             | _ -> failwith "Invalid equity matrix row")
        |> Array.of_list
    | _ -> failwith "Invalid equity matrix file"

  let solve ~sb_thresh ~bb_thresh ~iterations:_ ~log_every:_ =
    Printf.eprintf "Generating closed-form ranges...\n%!";

    (* Load/compute equity matrix *)
    let cache = "data/equity_matrix.json" in
    let equity =
      if Sys.file_exists cache then load_equity_matrix_from_json cache
      else
        let m = compute_equity_matrix () in
        save_equity_matrix_to_json cache m;
        m
    in

    (* SB’s break‐even equity for a 1 bb vs 2 bb all‐in - assume pot = 1+2=3 bb,
       and call=2 bb --> 3/(3+2)=0.60 *)
    let sb_thresh = 0.60 in

    (* BB’s break‐even equity for the same spot *)
    let bb_thresh = 0.40 in

    (* Compute SB push frequencies with a logistic mix centered around
       sb_thresh, introducing balance into the ranges *)
    let k = 10.0 in
    let logistic x = 1.0 /. (1.0 +. exp (-.k *. (x -. sb_thresh))) in
    let sb_ranges =
      Array.init num_hands (fun i ->
          let total_p =
            Array.fold_left (fun acc e -> acc +. logistic e) 0.0 equity.(i)
          in
          total_p /. float_of_int num_hands)
    in

    (* Compute BB call frequencies based on when SB equity < (1 - bb_thresh) *)
    let bb_ranges =
      Array.init num_hands (fun j ->
          let limit = 1.0 -. bb_thresh in
          let cntr = ref 0 in
          for i = 0 to num_hands - 1 do
            if equity.(i).(j) < limit then incr cntr
          done;
          float_of_int !cntr /. float_of_int num_hands)
    in

    let write_json_with_newlines file json =
      let compact = Yojson.Basic.to_string json in
      let with_nl = String.split_on_char ',' compact |> String.concat ",\n" in
      let oc = open_out file in
      output_string oc with_nl;
      close_out oc
    in

    (* Write JSON outputs *)
    let to_assoc arr =
      Array.mapi (fun idx v -> (hand_bucket_of_index idx, `Float v)) arr
      |> Array.to_list
    in
    write_json_with_newlines "data/ip_ranges.json" (`Assoc (to_assoc sb_ranges));
    write_json_with_newlines "data/oop_ranges.json"
      (`Assoc (to_assoc bb_ranges));

    (* Build strategy arrays *)
    let sb_strat = Array.map (fun p -> [| 1.0 -. p; p |]) sb_ranges in
    let bb_strat = Array.map (fun c -> [| 1.0 -. c; c |]) bb_ranges in

    Printf.eprintf "Ranges generated and JSON written.\n%!";
    (sb_strat, bb_strat)
end
