open Card
open Deck
open Hand
open Equity
open Buckets

module Equilibrium = struct
  let num_hands = Array.length bucket_list

  (* Build the Monte Carlo equity matrix with progress logging *)
  let compute_equity_matrix () : float array array =
    Printf.eprintf "Initializing equity matrix for %d hand buckets...\n%!"
      num_hands;
    let m =
      Array.init num_hands (fun i ->
          (* log every 10 rows to track progress *)
          if i mod 10 = 0 then
            Printf.eprintf "[Equity] computing row %d/%d\n%!" (i + 1) num_hands;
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
              let (w1, _), tie = equity_exact h1 h2 deck1 in
              w1 +. (tie /. 2.0)))
    in
    Printf.eprintf "Equity matrix completed.\n%!";
    m

  let solve ~iterations ~log_every =
    (* Defer heavy equity setup until after initial prints *)
    let equity = compute_equity_matrix () in

    (* Arrays for regrets and cumulative strategy *)
    let regret_sb = Array.init num_hands (fun _ -> [| 0.; 0. |]) in
    let sum_sb = Array.init num_hands (fun _ -> [| 0.; 0. |]) in
    let regret_bb = Array.init num_hands (fun _ -> [| 0.; 0. |]) in
    let sum_bb = Array.init num_hands (fun _ -> [| 0.; 0. |]) in

    let get_strat regrets =
      let pos = Array.map (fun x -> if x > 0. then x else 0.) regrets in
      let s = Array.fold_left ( +. ) 0. pos in
      if s > 0. then Array.map (fun x -> x /. s) pos else [| 0.5; 0.5 |]
    in

    for t = 1 to iterations do
      (* SB update: push vs fold *)
      for i = 0 to num_hands - 1 do
        let strat_sb = get_strat regret_sb.(i) in
        let v_f = -0.5 in
        let v_p = ref 0. in
        for j = 0 to num_hands - 1 do
          let strat_bb = get_strat regret_bb.(j) in
          let e = equity.(i).(j) in
          let u_pf = 1.0 in
          let u_pc = (2.0 *. e) -. 1.0 in
          v_p :=
            !v_p
            +. ((strat_bb.(0) *. u_pf) +. (strat_bb.(1) *. u_pc))
               /. float num_hands
        done;
        let v_p = !v_p in
        let util = (strat_sb.(0) *. v_f) +. (strat_sb.(1) *. v_p) in
        regret_sb.(i).(0) <- regret_sb.(i).(0) +. (v_f -. util);
        regret_sb.(i).(1) <- regret_sb.(i).(1) +. (v_p -. util);
        sum_sb.(i).(0) <- sum_sb.(i).(0) +. strat_sb.(0);
        sum_sb.(i).(1) <- sum_sb.(i).(1) +. strat_sb.(1)
      done;

      (* BB update: call vs fold *)
      for j = 0 to num_hands - 1 do
        let strat_bb = get_strat regret_bb.(j) in
        let v_f = -1.0 in
        let v_c = ref 0. in
        for i = 0 to num_hands - 1 do
          let strat_sb = get_strat regret_sb.(i) in
          let e = equity.(i).(j) in
          let u_cf = 1.0 -. (2.0 *. e) in
          v_c := !v_c +. (strat_sb.(1) *. u_cf /. float num_hands)
        done;
        let v_c = !v_c in
        let util = (strat_bb.(0) *. v_f) +. (strat_bb.(1) *. v_c) in
        regret_bb.(j).(0) <- regret_bb.(j).(0) +. (v_f -. util);
        regret_bb.(j).(1) <- regret_bb.(j).(1) +. (v_c -. util);
        sum_bb.(j).(0) <- sum_bb.(j).(0) +. strat_bb.(0);
        sum_bb.(j).(1) <- sum_bb.(j).(1) +. strat_bb.(1)
      done;

      (* Progress logging *)
      if t mod log_every = 0 then
        let sum_pos arr =
          Array.fold_left
            (fun acc row ->
              acc
              +. Array.fold_left
                   (fun a x -> a +. if x > 0. then x else 0.)
                   0. row)
            0. arr
        in
        let total = sum_pos regret_sb +. sum_pos regret_bb in
        Printf.printf "[%8d] total_pos_regret=%.6f\n%!" t total
    done;

    let avg arr =
      Array.map
        (fun row ->
          let s = row.(0) +. row.(1) in
          if s > 0. then [| row.(0) /. s; row.(1) /. s |] else [| 0.5; 0.5 |])
        arr
    in
    (avg sum_sb, avg sum_bb)
end
