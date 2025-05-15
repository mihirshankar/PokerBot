open Nlh.Equilibrium.Equilibrium
open Nlh.Buckets

let () =
  Printf.eprintf ">> STARTING SOLVE <<\n%!";
  if Array.length Sys.argv <> 3 then (
    Printf.eprintf "Usage: %s <iterations> <log_every>\n%!" Sys.argv.(0);
    exit 1);
  let iterations = int_of_string Sys.argv.(1) in
  let log_every = int_of_string Sys.argv.(2) in
  Printf.eprintf "Running solve with %d iters, log_every=%d\n%!" iterations
    log_every;
  let sb_strat, bb_strat =
    solve ~sb_thresh:0.6 ~bb_thresh:0.4 ~iterations ~log_every
  in
  Printf.eprintf ">> SOLVE COMPLETED <<\n%!";
  Array.iteri
    (fun i row ->
      let bucket = hand_bucket_of_index i in
      Printf.printf "%3s   SB_push=%.3f   BB_call=%.3f\n%!" bucket row.(1)
        bb_strat.(i).(1))
    sb_strat
