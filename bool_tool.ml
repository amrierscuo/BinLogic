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

let read_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let max_steps = 10_000_000

let run_machine path input =
  let stop message = prerr_endline ("Error: " ^ message); exit 1 in
  match Turing.load Turing.standard (read_file path) input with
  | exception Sys_error message -> stop message
  | exception Turing.Error (line, message) -> stop (Printf.sprintf "line %d: %s" line message)
  | machine ->
    let machine, reason = Turing.run max_steps machine in
    print_endline ("Tape:  " ^ Turing.contents machine.tape);
    print_endline ("State: " ^ machine.state);
    print_endline (Printf.sprintf "Steps: %d" machine.steps);
    (match reason with
     | Turing.Halted reason -> print_endline reason
     | Turing.Paused -> print_endline "Stopped at a breakpoint"
     | Turing.Limit -> print_endline "Still running: stopped here")

let run_bytecode path =
  match Bytecode.run (Bytecode.start (Bytecode.load (read_file path))) with
  | machine -> print_string machine.output
  | exception (Bytecode.Error message | Sys_error message) ->
    prerr_endline ("Error: " ^ message);
    exit 1

let main () =
  match List.tl (Array.to_list Sys.argv) with
  | [ "--machine"; path ] -> run_machine path ""
  | [ "--machine"; path; input ] -> run_machine path input
  | [ "--bytecode"; path ] -> run_bytecode path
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
