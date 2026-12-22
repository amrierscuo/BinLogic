(* What the page can ask: the commands of BinLogic and one Turing machine. *)

open Js_of_ocaml

let text value = Js.Unsafe.inject (Js.string value)
let number (value : int) = Js.Unsafe.inject value
let flag value = Js.Unsafe.inject (Js.bool value)
let list convert values = Js.Unsafe.inject (Js.array (Array.of_list (List.map convert values)))
let record fields = Js.Unsafe.inject (Js.Unsafe.obj (Array.of_list fields))

(* ---- Logic ---- *)

let session = ref Commands.start

let command line =
  match Commands.execute !session (Js.to_string line) with
  | Commands.Quit -> text ""
  | Commands.Reply (state, answer) ->
    session := state;
    text answer

let machine_of line =
  match
    Turing.of_expression
      (Logic.substitute !session.Commands.definitions (Logic.parse (Js.to_string line)))
  with
  | program, input -> record [ ("program", text program); ("input", text input) ]
  | exception Logic.Error message -> record [ ("error", text message) ]

(* ---- Turing machine ---- *)

(* Undo goes back through these. Machines share their tapes, so keeping many is cheap. *)
let max_history = 20_000

let current = ref (Turing.load Turing.standard "" "")
let recent = ref []
let recent_count = ref 0
let older = ref []

let remember machine =
  if !recent_count = max_history then begin
    older := !recent;
    recent := [];
    recent_count := 0
  end;
  recent := machine :: !recent;
  incr recent_count

let forget () =
  recent := [];
  recent_count := 0;
  older := []

let load program input one_way nondeterministic =
  let options =
    { Turing.one_way = Js.to_bool one_way; nondeterministic = Js.to_bool nondeterministic }
  in
  match Turing.load options (Js.to_string program) (Js.to_string input) with
  | machine ->
    current := machine;
    forget ();
    record []
  | exception Turing.Error (line, message) ->
    record [ ("line", number line); ("error", text message) ]

(* Returns why it stopped, or an empty text if it can go on. *)
let run steps =
  let machine, stop = Turing.run steps !current in
  if machine.steps > !current.steps then remember !current;
  current := machine;
  match stop with
  | Turing.Halted reason -> text reason
  | Turing.Paused -> text "Stopped at a breakpoint"
  | Turing.Limit -> text ""

let undo () =
  let back machine rest =
    current := machine;
    recent := rest
  in
  match !recent, !older with
  | machine :: rest, _ ->
    back machine rest;
    decr recent_count
  | [], machine :: rest ->
    back machine rest;
    older := [];
    recent_count := max_history - 1
  | [], [] -> ()

let view radius =
  let machine = !current in
  let line, reason =
    match Turing.next machine with
    | Ok rule -> (rule.line, "")
    | Result.Error reason -> (0, reason)
  in
  record
    [ ("cells", list text (Turing.window radius machine.tape));
      ("position", number machine.tape.position);
      ("contents", text (Turing.contents machine.tape));
      ("state", text machine.state);
      ("steps", number machine.steps);
      ("line", number line);
      ("reason", text reason);
      ("undo", flag (!recent <> [] || !older <> [])) ]

let examples =
  let example (e : Machines.example) =
    record
      [ ("title", text e.title); ("program", text e.program); ("input", text e.input);
        ("nondeterministic", flag e.options.nondeterministic);
        ("oneWay", flag e.options.one_way) ]
  in
  list example Machines.all

let () =
  Js.export "binlogic"
    (Js.Unsafe.obj
       [| ("command", Js.Unsafe.inject (Js.wrap_callback command));
          ("machineOf", Js.Unsafe.inject (Js.wrap_callback machine_of));
          ("load", Js.Unsafe.inject (Js.wrap_callback load));
          ("run", Js.Unsafe.inject (Js.wrap_callback run));
          ("undo", Js.Unsafe.inject (Js.wrap_callback undo));
          ("view", Js.Unsafe.inject (Js.wrap_callback view));
          ("examples", examples) |])
