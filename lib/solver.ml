open GameState
open Card

let output_decision state cards =
  match Random.int 2 with
  | 0 -> false
  | 1 -> true
  | _ -> failwith "Sanity check failed."
