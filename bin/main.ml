(* Collection of parameters that the computer takes in:

   let ref flop_cards = Array.make "a" let ref turn = "a" let ref river = "a"
   let ref hole_cards = "a"

   let betting_history = "a"

   let big_blind = 200

   let stack_size = 4.5

   let ranges = "a" *)

let rec main_loop () =
  Printf.printf "Enter: Continue to continue. or Exit to exit.";
  let input = read_line () in
  match input with
  | "Continue" -> main_loop ()
  | "Exit" ->
      Printf.printf "EXIT";
      flush stdout;
      exit 0
  | _ ->
      Printf.printf "Invalid input. Try again.\n";
      main_loop ()

let () = main_loop ()
