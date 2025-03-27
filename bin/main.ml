let rec main_loop () =
  Printf.printf "Enter: Continue to continue. or Exit to exit.";
  let input = read_line () in
  match input with
  | "Continue " -> main_loop ()
  | "Exit" -> Printf.printf "EXIT"
  | _ ->
      Printf.printf "Invalid input. Try again.\n";
      main_loop ()

let () = main_loop ()
