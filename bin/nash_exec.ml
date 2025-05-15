open Nlh.Buckets
open Nlh.Equilibrium.Equilibrium

let () =
  if Array.length Sys.argv <> 1 then begin
    Printf.eprintf "Usage: %s\n%!" Sys.argv.(0);
    exit 1
  end;

  Printf.eprintf ">> STARTING SOLVE <<\n%!";
  (* 0.6 and 0.4 are predetermined break-even thresholds based on SB and BB
     scenarios. BB: call_amt/(pot_call_amt) = 2/5 = 0.4, SB = 1 - 0.4 = 0.6 *)
  let sb_strat, bb_strat = solve 0.6 0.4 in
  Printf.eprintf ">> SOLVE COMPLETED <<\n%!";

  Array.iteri
    (fun i sb_row ->
      let bucket = hand_bucket_of_index i in
      let sb_freq = sb_row.(1) in
      let bb_freq = bb_strat.(i).(1) in
      Printf.printf "%3s   SB_push=%.3f   BB_call=%.3f\n%!" bucket sb_freq
        bb_freq)
    sb_strat
