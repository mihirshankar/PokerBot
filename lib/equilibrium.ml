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
          (* Log every row *)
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

  (* JSON I/O for equity matrix *)
  let save_eq_to_json file mat =
    let json_rows =
      mat
      |> Array.map (fun row ->
             `List (Array.to_list (Array.map (fun x -> `Float x) row)))
      |> Array.to_list
    in
    `List json_rows |> Yojson.Basic.to_file file

  let load_eq_from_json file =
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

  let compute_ranges sb_thresh bb_thresh k equity =
    let n = Array.length equity in
    (* logistic mixer centered on sb_thresh *)
    let logistic x = 1.0 /. (1.0 +. exp (-.k *. (x -. sb_thresh))) in
    (* SB push frequencies *)
    let sb =
      Array.init n (fun i ->
          let total =
            Array.fold_left (fun acc e -> acc +. logistic e) 0.0 equity.(i)
          in
          total /. float_of_int n)
    in
    (* BB call frequencies *)
    let bb =
      Array.init n (fun j ->
          let limit = 1.0 -. bb_thresh in
          let cnt = ref 0 in
          for i = 0 to n - 1 do
            if equity.(i).(j) < limit then incr cnt
          done;
          float_of_int !cnt /. float_of_int n)
    in
    (sb, bb)

  let solve sb_thresh bb_thresh =
    Printf.eprintf "Generating closed-form ranges...\n%!";
    (* Load or build equity matrix *)
    let cache = "data/equity_matrix.json" in
    let equity =
      if Sys.file_exists cache then load_eq_from_json cache
      else
        let m = compute_equity_matrix () in
        save_eq_to_json cache m;
        m
    in
    let sb_ranges, bb_ranges = compute_ranges sb_thresh bb_thresh 10. equity in
    let write_json_with_newlines file json =
      let compact = Yojson.Basic.to_string json in
      let with_nl = String.split_on_char ',' compact |> String.concat ",\n" in
      let oc = open_out file in
      output_string oc with_nl;
      close_out oc
    in
    let write_txt file arr =
      let oc = open_out file in
      Array.iteri
        (fun idx value ->
          let label = hand_bucket_of_index idx in
          Printf.fprintf oc "%s:%.4f," label value)
        arr;
      close_out oc
    in
    let to_assoc arr =
      Array.mapi (fun idx v -> (hand_bucket_of_index idx, `Float v)) arr
      |> Array.to_list
    in
    write_json_with_newlines "data/ip_ranges.json" (`Assoc (to_assoc sb_ranges));
    write_json_with_newlines "data/oop_ranges.json"
      (`Assoc (to_assoc bb_ranges));
    write_txt "data/ip_ranges.txt" sb_ranges;
    write_txt "data/oop_ranges.txt" bb_ranges;

    (* Build strategy arrays *)
    let sb_strat = Array.map (fun p -> [| 1.0 -. p; p |]) sb_ranges in
    let bb_strat = Array.map (fun c -> [| 1.0 -. c; c |]) bb_ranges in
    Printf.eprintf "Ranges generated and JSON written.\n%!";
    (sb_strat, bb_strat)
end
