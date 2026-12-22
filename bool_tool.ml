(* With arguments, run them as one command. Without, start the interactive tool. *)

let rec loop state =
  print_string "> ";
  match read_line () with
  | exception End_of_file -> print_newline ()
  | line ->
    (match Commands.execute state line with
     | Commands.Quit -> ()
     | Commands.Reply (state, text) ->
       if text <> "" then print_endline text;
       loop state)

let main () =
  match List.tl (Array.to_list Sys.argv) with
  | [] ->
    print_endline "BinLogic. Type 'help' for the commands, 'exit' to quit.";
    loop Commands.start
  | words ->
    (match Commands.run Commands.start (String.trim (String.concat " " words)) with
     | Commands.Quit -> ()
     | Commands.Reply (_, text) -> print_endline text
     | exception Logic.Error message ->
       prerr_endline ("Error: " ^ message);
       exit 1)

let () = main ()
