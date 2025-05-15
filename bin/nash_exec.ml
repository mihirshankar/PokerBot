open Nlh.Equilibrium.Equilibrium
open Nlh.Buckets

let () =
  Printf.eprintf ">> STARTING SOLVE <<\n%!";
  if Array.length Sys.argv <> 1 then (
    Printf.eprintf "Usage: %s\n%!" Sys.argv.(0);
    exit 1);
  let sb_strat, bb_strat = solve 0.6 0.4 in
  Printf.eprintf ">> SOLVE COMPLETED <<\n%!";
  Array.iteri
    (fun i row ->
      let bucket = hand_bucket_of_index i in
      Printf.printf "%3s   SB_push=%.3f   BB_call=%.3f\n%!" bucket row.(1)
        bb_strat.(i).(1))
    sb_strat
