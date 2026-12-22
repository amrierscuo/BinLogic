(* Turing machines: programs, tapes and execution.
   A program has one rule per line: <state> <read> <write> <direction> <next state>. *)

exception Error of int * string (* line of the program, message *)

type pattern = Any | This of string
type direction = Left | Right | Stay

type rule =
  { line : int;
    state : pattern;
    read : pattern;
    write : pattern;
    direction : direction;
    next : pattern;
    pause : bool }

module Rules = Map.Make (struct
  type t = pattern * pattern
  let compare = compare
end)

(* Rules with the same state and symbol, in the order of the program. *)
type program = rule list Rules.t

type options = { one_way : bool; nondeterministic : bool }

let standard = { one_way = false; nondeterministic = false }
let blank = "_"
let initial_state = "0"

(* ---- Parsing ---- *)

let characters text =
  let rec split i =
    if i >= String.length text then []
    else
      let length = Uchar.utf_decode_length (String.get_utf_8_uchar text i) in
      String.sub text i length :: split (i + length)
  in
  split 0

let words text =
  String.map (fun c -> if c = '\t' || c = '\r' then ' ' else c) text
  |> String.split_on_char ' '
  |> List.filter (fun word -> word <> "")

let without_comment line =
  match String.index_opt line ';' with
  | Some i -> String.sub line 0 i
  | None -> line

let pattern text = if text = "*" then Any else This text

let parse_rule line text =
  let fail message = raise (Error (line, message)) in
  let symbol text =
    match characters text with
    | [ _ ] -> pattern text
    | _ -> fail ("\"" ^ text ^ "\" is not a single symbol")
  in
  let build state read write direction next pause =
    let direction =
      match direction with
      | "l" | "L" -> Left
      | "r" | "R" -> Right
      | "*" -> Stay
      | other -> fail ("the direction must be l, r or *, not \"" ^ other ^ "\"")
    in
    Some
      { line; state = pattern state; read = symbol read; write = symbol write;
        direction; next = pattern next; pause }
  in
  match words (without_comment text) with
  | [] -> None
  | [ state; read; write; direction; next ] -> build state read write direction next false
  | [ state; read; write; direction; next; "!" ] -> build state read write direction next true
  | _ -> fail "a rule needs five parts: state, read, write, direction, next state"

let parse options text : program =
  let add rules rule =
    let key = (rule.state, rule.read) in
    match Rules.find_opt key rules with
    | Some (first :: _) when not options.nondeterministic ->
      raise
        (Error
           ( rule.line,
             Printf.sprintf "line %d already has a rule for this state and symbol" first.line ))
    | Some others -> Rules.add key (others @ [ rule ]) rules
    | None -> Rules.add key [ rule ] rules
  in
  String.split_on_char '\n' text
  |> List.mapi (fun i line -> parse_rule (i + 1) line)
  |> List.filter_map Fun.id
  |> List.fold_left add Rules.empty

(* ---- Tape ---- *)

(* The cells on each side start from the one next to the head. Beyond the lists it is all blank. *)
type tape = { left : string list; head : string; right : string list; position : int }

let push cell cells = if cells = [] && cell = blank then [] else cell :: cells

let pop cells =
  match cells with
  | [] -> (blank, [])
  | cell :: rest -> (cell, rest)

let shift options direction tape =
  match direction with
  | Stay -> tape
  | Left when options.one_way && tape.position = 0 -> tape
  | Left ->
    let head, left = pop tape.left in
    { left; head; right = push tape.head tape.right; position = tape.position - 1 }
  | Right ->
    let head, right = pop tape.right in
    { left = push tape.head tape.left; head; right; position = tape.position + 1 }

(* A * in the input marks where the head starts. A space is a blank cell. *)
let tape_of_string text =
  let rec place seen cells =
    match cells with
    | "*" :: rest -> Some (seen, rest)
    | cell :: rest -> place (cell :: seen) rest
    | [] -> None
  in
  let cells = List.map (fun c -> if c = " " then blank else c) (characters text) in
  let before, after = Option.value (place [] cells) ~default:([], cells) in
  let head, right = pop (List.filter (fun cell -> cell <> "*") after) in
  { left = List.fold_right push before []; head; right = List.fold_right push right [];
    position = List.length before }

(* The [radius] cells on each side of the head, from left to right. *)
let window radius tape =
  let rec take n cells =
    if n = 0 then []
    else
      let cell, rest = pop cells in
      cell :: take (n - 1) rest
  in
  List.rev_append (take radius tape.left) (tape.head :: take radius tape.right)

(* What is written on the tape, without the blanks around it. *)
let contents tape =
  let rec trim cells =
    match cells with
    | cell :: rest when cell = blank -> trim rest
    | _ -> cells
  in
  let cells = List.rev_append tape.left (tape.head :: tape.right) in
  String.concat "" (List.rev (trim (List.rev (trim cells))))

(* ---- Execution ---- *)

(* A nondeterministic machine follows a path chosen in advance. *)
type guide = Alone | Follow of rule list | Lost of string

type machine =
  { program : program;
    options : options;
    guide : guide;
    tape : tape;
    state : string;
    steps : int }

let starts_with prefix text =
  String.length text >= String.length prefix
  && String.sub text 0 (String.length prefix) = prefix

let is_final state = starts_with "halt" state

(* The most precise rules win: a state or symbol given by name comes before *. *)
let applicable machine =
  let state = This machine.state and read = This machine.tape.head in
  let find key = Rules.find_opt key machine.program in
  List.find_map find [ (state, read); (state, Any); (Any, read); (Any, Any) ]
  |> Option.value ~default:[]

let apply machine rule =
  let value pattern current = match pattern with Any -> current | This text -> text in
  let tape = { machine.tape with head = value rule.write machine.tape.head } in
  { machine with
    tape = shift machine.options rule.direction tape;
    state = value rule.next machine.state;
    steps = machine.steps + 1 }

let next machine =
  if is_final machine.state then Result.Error ("Stopped in state " ^ machine.state)
  else
    match machine.guide with
    | Follow (rule :: _) -> Ok rule
    | Follow [] -> Result.Error "The path is finished"
    | Lost message -> Result.Error message
    | Alone ->
      (match applicable machine with
       | rule :: _ -> Ok rule
       | [] ->
         Result.Error
           (Printf.sprintf "No rule for state %s reading %s" machine.state machine.tape.head))

let step machine =
  let continue rule =
    let guide =
      match machine.guide with
      | Follow (_ :: rest) -> Follow rest
      | guide -> guide
    in
    ({ (apply machine rule) with guide }, rule)
  in
  Result.map continue (next machine)

type stop = Halted of string | Paused | Limit

let rec run limit machine =
  if limit = 0 then (machine, Limit)
  else
    match step machine with
    | Result.Error reason -> (machine, Halted reason)
    | Ok (machine, rule) -> if rule.pause then (machine, Paused) else run (limit - 1) machine

module Seen = Set.Make (struct
  type t = string * tape
  let compare = compare
end)

let max_configurations = 100_000

(* Breadth-first search of the shortest path to a final state other than halt-reject. *)
let search machine =
  let accepts state = is_final state && not (starts_with "halt-reject" state) in
  let queue = Queue.create () in
  Queue.add (machine, []) queue;
  let rec visit seen count =
    match Queue.take_opt queue with
    | None -> Lost "No choice leads to an accepting state"
    | Some (machine, path) when accepts machine.state -> Follow (List.rev path)
    | Some _ when count >= max_configurations ->
      Lost (Printf.sprintf "No accepting path in the first %d configurations" count)
    | Some (machine, path) ->
      let extend seen rule =
        let reached = apply machine rule in
        let key = (reached.state, reached.tape) in
        if Seen.mem key seen then seen
        else begin
          Queue.add (reached, rule :: path) queue;
          Seen.add key seen
        end
      in
      let rules = if is_final machine.state then [] else applicable machine in
      visit (List.fold_left extend seen rules) (count + 1)
  in
  visit (Seen.singleton (machine.state, machine.tape)) 0

let load options program input =
  let machine =
    { program = parse options program; options; guide = Alone;
      tape = tape_of_string input; state = initial_state; steps = 0 }
  in
  if options.nondeterministic then { machine with guide = search machine } else machine

(* ---- From logic to machines ---- *)

(* A machine that reads the values of the variables and leaves the value of the expression.
   A state stands for what is left to decide: the part of the truth table still possible.
   Equal parts share the same state, which keeps the machine small. *)
let of_expression e =
  let names = Logic.table_variables e in
  let table =
    Logic.truth_table e
    |> List.map (fun (_, value) -> if value then "1" else "0")
    |> String.concat ""
  in
  let constant table = String.for_all (fun c -> c = table.[0]) table in
  let halves table =
    let half = String.length table / 2 in
    [ ("0", String.sub table 0 half); ("1", String.sub table half half) ]
  in
  (* One list of states for each variable, as pairs of truth table and name. *)
  let rec levels first names tables =
    match names with
    | [] -> []
    | name :: names ->
      let label i table =
        (table, if first then initial_state else Printf.sprintf "read-%s-%d" name (i + 1))
      in
      let reached =
        List.concat_map (fun table -> List.map snd (halves table)) tables
        |> List.filter (fun table -> not (constant table))
        |> List.sort_uniq compare
      in
      List.mapi label tables :: levels false names reached
  in
  let decided table = if table.[0] = '1' then "true" else "false" in
  let rec rules levels =
    match levels with
    | [] -> []
    | states :: rest ->
      let following = match rest with [] -> [] | states :: _ -> states in
      let target table =
        if constant table then decided table else List.assoc table following
      in
      List.concat_map
        (fun (table, state) ->
          List.map
            (fun (bit, half) -> Printf.sprintf "%s %s _ r %s" state bit (target half))
            (halves table))
        states
      @ rules rest
  in
  let finish state digit =
    [ state ^ " _ " ^ digit ^ " * halt"; state ^ " * _ r " ^ state ]
  in
  let body =
    if constant table then finish initial_state (String.make 1 table.[0])
    else
      rules (levels true names [ table ])
      @ ("" :: "; The value is known: erase the rest and write it." :: finish "true" "1")
      @ finish "false" "0"
  in
  let input = String.make (List.length names) '1' in
  let about =
    if names = [] then "; The input is not used."
    else "; Input: the values of " ^ String.concat ", " names ^ ", for example " ^ input
  in
  (String.concat "\n" (("; Value of " ^ Logic.to_string e) :: about :: "" :: body), input)
