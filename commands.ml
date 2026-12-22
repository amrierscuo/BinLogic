(* The commands of the interactive tool. Each one takes text and returns text. *)

type state = { definitions : (string * Logic.expr) list }

type reply =
  | Reply of state * string
  | Quit

let start = { definitions = [] }

let help =
  String.concat "\n"
    [ "Type an expression, for example: a and (b or not c) -> d";
      "";
      "  table E        truth table";
      "  simplify E     a shorter equivalent expression";
      "  dnf E          sum of products";
      "  cnf E          product of sums";
      "  sat E          find values that make E true";
      "  valid E        check whether E is always true";
      "  equal E , F    check whether E and F are equivalent";
      "  turing E       a Turing machine that computes E";
      "  name = E       use a name for an expression";
      "  defs           list the names defined so far";
      "  clear          forget all the names";
      "  help, exit";
      "";
      "Operators, from the tightest: not (! ~), and (&), xor (^), or (|),";
      "implies (->), equiv (<->). Constants: One, Zero, true, false, 1, 0." ]

let digit value = if value then "1" else "0"

let show_values values =
  String.concat ", " (List.map (fun (name, value) -> name ^ "=" ^ digit value) values)

let table e =
  let names = Logic.table_variables e in
  let row cells = String.concat " " cells in
  let pad name text = text ^ String.make (String.length name - 1) ' ' in
  let header = row names ^ " | " ^ Logic.to_string e in
  let line (values, result) =
    row (List.map (fun (name, value) -> pad name (digit value)) values) ^ " | " ^ digit result
  in
  let separator = String.make (String.length (row names) + 1) '-' ^ "+--" in
  String.concat "\n" (header :: separator :: List.map line (Logic.truth_table e))

let validity e =
  match Logic.satisfy (Logic.Not e) with
  | None -> "Always true"
  | Some values -> "Not always true: it is false when " ^ show_values values

let satisfiable e =
  match Logic.satisfy e with
  | None -> "Never true"
  | Some [] -> "Always true"
  | Some values -> "True when " ^ show_values values

let equivalence a b =
  match Logic.difference a b with
  | None -> "Equivalent"
  | Some [] -> "Different"
  | Some values -> "Different when " ^ show_values values

let evaluate e =
  if Logic.variables e = [] then "Result: " ^ string_of_bool (Logic.eval (fun _ -> false) e)
  else
    match Logic.satisfy e, Logic.satisfy (Logic.Not e) with
    | None, _ -> "Always false"
    | _, None -> "Always true"
    | Some yes, Some no ->
      let examples = [ "True when " ^ show_values yes; "False when " ^ show_values no ] in
      let lines =
        if List.length (Logic.variables e) > Logic.max_table_variables then examples
        else ("Simplified: " ^ Logic.to_string (Logic.simplify e)) :: examples
      in
      String.concat "\n" lines

(* Split at the first [separator], if present. *)
let split_at separator text =
  match String.index_opt text separator with
  | None -> None
  | Some i ->
    Some
      ( String.trim (String.sub text 0 i),
        String.trim (String.sub text (i + 1) (String.length text - i - 1)) )

let split_command line =
  match split_at ' ' line with
  | Some (word, rest) -> (String.lowercase_ascii word, rest)
  | None -> (String.lowercase_ascii line, "")

let command_names =
  [ "table"; "simplify"; "dnf"; "cnf"; "sat"; "valid"; "equal"; "turing"; "defs"; "clear"; "help"; "exit"; "quit" ]

let define state name text =
  if not (Logic.is_variable_name name) || List.mem (String.lowercase_ascii name) command_names then
    Logic.fail ("\"" ^ name ^ "\" cannot be used as a name");
  let value = Logic.substitute state.definitions (Logic.parse text) in
  let others = List.remove_assoc name state.definitions in
  Reply ({ definitions = (name, value) :: others }, name ^ " = " ^ Logic.to_string value)

let run state line =
  let parse text = Logic.substitute state.definitions (Logic.parse text) in
  let reply text = Reply (state, text) in
  let transform f text = reply (Logic.to_string (f (parse text))) in
  match split_at '=' line with
  | Some (name, text) -> define state name text
  | None ->
    (match split_command line with
     | "", _ -> reply ""
     | ("exit" | "quit"), "" -> Quit
     | "help", "" -> reply help
     | "clear", "" -> Reply (start, "All names forgotten")
     | "defs", "" ->
       let show (name, value) = name ^ " = " ^ Logic.to_string value in
       reply
         (match state.definitions with
          | [] -> "No names defined"
          | definitions -> String.concat "\n" (List.rev_map show definitions))
     | "table", text -> reply (table (parse text))
     | "simplify", text -> transform Logic.simplify text
     | "dnf", text -> transform Logic.dnf text
     | "cnf", text -> transform Logic.cnf text
     | "sat", text -> reply (satisfiable (parse text))
     | "valid", text -> reply (validity (parse text))
     | "turing", text -> reply (fst (Turing.of_expression (parse text)))
     | "equal", text ->
       (match split_at ',' text with
        | Some (a, b) -> reply (equivalence (parse a) (parse b))
        | None -> Logic.fail "write the two expressions separated by a comma")
     | _ -> reply (evaluate (parse line)))

(* As [run], but a mistake in the input becomes a message. *)
let execute state line =
  match run state (String.trim line) with
  | reply -> reply
  | exception Logic.Error message -> Reply (state, "Error: " ^ message)
