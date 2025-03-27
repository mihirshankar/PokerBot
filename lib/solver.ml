open Game_state
open Card

let output_decision state (c1, c2) =
  match Random.int 2 with
  | 0 -> false
  | 1 -> true
  | _ -> failwith "Sanity check failed."
