open Logic

let total = ref 0
let failures = ref 0

let check name passed =
  incr total;
  if not passed then begin
    incr failures;
    print_endline ("FAIL: " ^ name)
  end

let check_text name actual expected =
  check (Printf.sprintf "%s gave \"%s\", expected \"%s\"" name actual expected) (actual = expected)

let same_table a b = List.for_all (fun (_, value) -> value) (truth_table (Equiv (a, b)))

(* Operator-first syntax, without variables. *)
let test_constants () =
  List.iter
    (fun (input, expected) ->
      let actual =
        match parse input with
        | e -> string_of_bool (eval (fun _ -> false) e)
        | exception Error _ -> "error"
      in
      check_text input actual expected)
    [ ("One", "true"); ("Zero", "false"); ("Not One", "false"); ("Not Zero", "true");
      ("And One One", "true"); ("And One Zero", "false");
      ("And Zero One", "false"); ("And Zero Zero", "false");
      ("Or One One", "true"); ("Or One Zero", "true");
      ("Or Zero One", "true"); ("Or Zero Zero", "false");
      ("Xor One One", "false"); ("Xor One Zero", "true");
      ("Implies One One", "true"); ("Implies One Zero", "false");
      ("Implies Zero One", "true"); ("Implies Zero Zero", "true");
      ("Equiv One One", "true"); ("Equiv One Zero", "false");
      ("Equiv Zero One", "false"); ("Equiv Zero Zero", "true");
      ("And (Not Zero) One", "true"); ("And Not Zero One", "true");
      ("Implies (Or One Zero) (And One Zero)", "false");
      ("((One))", "true"); ("  and   one\tone ", "true"); ("1 & !0", "true");
      ("", "error"); ("And One", "error"); ("One Zero", "error");
      ("(One", "error"); ("One)", "error"); ("()", "error"); ("a $ b", "error") ]

let test_syntax () =
  let a = Var "a" and b = Var "b" and c = Var "c" in
  List.iter
    (fun (input, expected) -> check ("parse " ^ input) (parse input = expected))
    [ ("a or b and c", Or (a, And (b, c)));
      ("(a or b) and c", And (Or (a, b), c));
      ("a or b xor c", Or (a, Xor (b, c)));
      ("a xor b and c", Xor (a, And (b, c)));
      ("not a and b", And (Not a, b));
      ("a -> b -> c", Implies (a, Implies (b, c)));
      ("a and b and c", And (And (a, b), c));
      ("a or b <-> b -> c", Equiv (Or (a, b), Implies (b, c)));
      ("a&&b || !c", Or (And (a, b), Not c));
      ("~a ^ b", Xor (Not a, b));
      ("And a b or c", Or (And (a, b), c)) ];
  check "names are case sensitive" (variables (parse "A and a and x1'") = [ "A"; "a"; "x1'" ]);
  List.iter
    (fun (input, expected) ->
      let actual = match parse input with _ -> "no error" | exception Error message -> message in
      check_text ("error for " ^ input) actual expected)
    [ ("a and", "the expression is incomplete");
      ("(a or b", "a closing parenthesis is missing");
      ("a b", "unexpected \"b\" at column 3");
      ("a + b", "unexpected \"+\" at column 3") ]

let test_simplify () =
  List.iter
    (fun (input, expected) -> check_text ("simplify " ^ input) (to_string (simplify (parse input))) expected)
    [ ("a and One", "a"); ("a or not a", "One"); ("a and not a", "Zero");
      ("not not a", "a"); ("a and b or a and not b", "a");
      ("a or a and b", "a"); ("a or not a and b", "a or b");
      ("a xor b xor c", "a xor b xor c");
      ("(a or b) and (a or c)", "a or b and c");
      ("a and b or not a and c or b and c", "not a and c or a and b") ];
  check_text "dnf" (to_string (dnf (parse "a xor b"))) "not a and b or a and not b";
  check_text "cnf" (to_string (cnf (parse "a and b or c"))) "(a or c) and (b or c)"

let random_expr state depth =
  let rec go depth =
    let pair build = let a = go (depth - 1) in let b = go (depth - 1) in build a b in
    match if depth = 0 then Random.State.int state 6 else Random.State.int state 14 with
    | 0 -> One
    | 1 -> Zero
    | n when n < 6 -> Var (String.make 1 "abcd".[n - 2])
    | 6 | 7 -> Not (go (depth - 1))
    | 8 | 9 -> pair (fun a b -> And (a, b))
    | 10 -> pair (fun a b -> Or (a, b))
    | 11 -> pair (fun a b -> Xor (a, b))
    | 12 -> pair (fun a b -> Implies (a, b))
    | _ -> pair (fun a b -> Equiv (a, b))
  in
  go depth

(* On random expressions, every transformation must agree with the truth table. *)
let test_random () =
  let state = Random.State.make [| 42 |] in
  for _ = 1 to 300 do
    let e = random_expr state 5 in
    let text = to_string e in
    check ("print and parse " ^ text) (parse text = e);
    check ("reduce " ^ text) (same_table e (reduce e));
    check ("dnf " ^ text) (same_table e (dnf e));
    check ("cnf " ^ text) (same_table e (cnf e));
    check ("simplify " ^ text) (same_table e (simplify e) && size (simplify e) <= size e);
    let possible = List.exists snd (truth_table e) in
    check ("sat " ^ text)
      (match satisfy e with
       | None -> not possible
       | Some values -> possible && eval (fun name -> List.assoc name values) e)
  done

(* Pigeonhole principle: [holes + 1] pigeons do not fit in [holes] holes. *)
let pigeonhole holes =
  let at pigeon hole = Var (Printf.sprintf "p%d_%d" pigeon hole) in
  let range first last = List.init (max 0 (last - first + 1)) (fun i -> first + i) in
  let placed = List.map (fun p -> disjunction (List.map (at p) (range 1 holes))) (range 0 holes) in
  let apart =
    List.concat_map
      (fun h ->
        List.concat_map
          (fun p -> List.map (fun q -> Not (And (at p h, at q h))) (range (p + 1) holes))
          (range 0 holes))
      (range 1 holes)
  in
  conjunction (placed @ apart)

let test_sat () =
  check "pigeonhole has no solution" (satisfy (pigeonhole 4) = None);
  let names = List.init 40 (fun i -> Var (Printf.sprintf "x%02d" i)) in
  let chain = List.mapi (fun i x -> if i = 0 then x else Implies (List.nth names (i - 1), x)) names in
  check "chain of 40 variables"
    (match satisfy (conjunction chain) with
     | Some values -> List.length values = 40 && List.for_all snd values
     | None -> false);
  check "too many variables for a table"
    (match simplify (conjunction names) with _ -> false | exception Error _ -> true)

let test_commands () =
  let session lines =
    let step (state, _) line =
      match Commands.execute state line with
      | Commands.Reply (state, text) -> (state, text)
      | Commands.Quit -> (state, "quit")
    in
    snd (List.fold_left step (Commands.start, "") lines)
  in
  List.iter
    (fun (lines, expected) -> check_text (String.concat "; " lines) (session lines) expected)
    [ ([ "And One Zero" ], "Result: false");
      ([ "a and b" ], "Simplified: a and b\nTrue when a=1, b=1\nFalse when a=0, b=0");
      ([ "a -> a" ], "Always true"); ([ "a and not a" ], "Always false");
      ([ "table a and bb" ],
       "a bb | a and bb\n-----+--\n0 0  | 0\n0 1  | 0\n1 0  | 0\n1 1  | 1");
      ([ "equal not (a and b) , not a or not b" ], "Equivalent");
      ([ "equal a , not a and a" ], "Different when a=1");
      ([ "valid (a -> b) and a -> b" ], "Always true");
      ([ "valid a" ], "Not always true: it is false when a=0");
      ([ "sat a and not a" ], "Never true"); ([ "SAT a and not b" ], "True when a=1, b=0");
      ([ "x = a or b"; "y = not x"; "simplify y" ], "not (a or b)");
      ([ "x = a"; "x = not x"; "defs" ], "x = not a");
      ([ "x = a"; "clear"; "defs" ], "No names defined");
      ([ "and = a" ], "Error: \"and\" cannot be used as a name");
      ([ "table = a" ], "Error: \"table\" cannot be used as a name");
      ([ "equal a" ], "Error: write the two expressions separated by a comma");
      ([ "a and" ], "Error: the expression is incomplete");
      ([ "" ], ""); ([ "exit" ], "quit") ]

(* ---- Turing machines ---- *)

let finish options program input =
  let machine, reason = Turing.run 1_000_000 (Turing.load options program input) in
  (machine, reason)

let run_example (example : Machines.example) input =
  let machine, _ = finish example.options example.program input in
  (machine.state, Turing.contents machine.tape, machine.steps)

let rec binary n = if n < 2 then string_of_int n else binary (n / 2) ^ string_of_int (n mod 2)

let words_up_to length alphabet =
  let extend words = List.concat_map (fun w -> List.map (fun c -> w ^ c) alphabet) words in
  let rec grow n words = if n = 0 then words else words @ grow (n - 1) (extend words) in
  List.sort_uniq compare (grow length [ "" ])

let reverse text =
  String.init (String.length text) (fun i -> text.[String.length text - 1 - i])

let balanced text =
  let depth =
    String.fold_left
      (fun depth c -> if depth < 0 then depth else if c = '(' then depth + 1 else depth - 1)
      0 text
  in
  depth = 0

let contains_101 text =
  let found = ref false in
  for i = 0 to String.length text - 3 do
    if String.sub text i 3 = "101" then found := true
  done;
  !found

let test_machines () =
  let state example input = let state, _, _ = run_example example input in state in
  let tape example input = let _, tape, _ = run_example example input in tape in
  let verdict accepted = if accepted then "halt-accept" else "halt-reject" in
  List.iter
    (fun word ->
      check_text ("palindrome " ^ word) (state Machines.palindrome word)
        (verdict (word = reverse word));
      check ("guess " ^ word)
        (state Machines.guess word = "halt-accept" = contains_101 word))
    (words_up_to 7 [ "0"; "1" ]);
  List.iter
    (fun word ->
      check_text ("parentheses " ^ word) (state Machines.parentheses word)
        (verdict (balanced word)))
    (words_up_to 6 [ "("; ")" ]);
  for a = 0 to 20 do
    check_text "increment" (tape Machines.increment (binary a)) (binary (a + 1));
    for b = 0 to 20 do
      check_text "addition" (tape Machines.addition (binary a ^ "+" ^ binary b)) (binary (a + b))
    done
  done;
  check "hello world" (run_example Machines.hello "" = ("halt", "hello_world", 11));
  check "busy beaver" (run_example Machines.beaver "" = ("halt", "1_111111111111", 107))

let test_bytecode () =
  let channel = open_in_bin "demo/hello.byte" in
  let file = really_input_string channel (in_channel_length channel) in
  close_in channel;
  let program = Bytecode.load file in
  let machine = Bytecode.(run (start program)) in
  check_text "bytecode output" machine.output "hello world\n";
  check "bytecode steps" (machine.steps = 13 && machine.buffer = "");
  check "every byte is explained"
    (String.concat "" (List.map (fun (row : Bytecode.row) -> row.bytes) program.rows) = file);
  (* A damaged file may work or be refused, but nothing else. *)
  let survives name file =
    check name
      (match Bytecode.(run (start (load file))) with
       | _ | exception Bytecode.Error _ -> true
       | exception _ -> false)
  in
  String.iteri
    (fun i _ ->
      survives (Printf.sprintf "first %d bytes" i) (String.sub file 0 i);
      survives (Printf.sprintf "without the first %d bytes" i) (String.sub file i (String.length file - i));
      List.iter
        (fun byte ->
          survives (Printf.sprintf "byte %d is %d" i byte)
            (String.mapi (fun j c -> if i = j then Char.chr byte else c) file))
        [ 0; 1; 5; 19; 97; 127; 128; 255 ])
    file

(* The generated machine gives the value of the expression on every row of its table. *)
let test_from_logic () =
  let agrees e =
    let program, _ = Turing.of_expression e in
    List.iter
      (fun (values, result) ->
        let input = String.concat "" (List.map (fun (_, v) -> if v then "1" else "0") values) in
        let machine, _ = finish Turing.standard program input in
        check ("machine for " ^ to_string e ^ " on " ^ input)
          (machine.state = "halt" && Turing.contents machine.tape = (if result then "1" else "0")))
      (truth_table e)
  in
  List.iter (fun text -> agrees (parse text))
    [ "One"; "Zero"; "a"; "not a"; "a or not a"; "a and b"; "a xor b xor c xor d";
      "a and b or a and c or b and c"; "halt and true1"; "(a -> b) <-> (c or d and e)" ];
  let program, _ = Turing.of_expression (parse "a xor b xor c xor d xor e xor f") in
  check "equal cases share a state" (List.length (String.split_on_char '\n' program) < 35)

let test_turing_rules () =
  let result ?(options = Turing.standard) program input =
    match finish options (String.concat "\n" program) input with
    | machine, Turing.Halted _ -> machine.state ^ ":" ^ Turing.contents machine.tape
    | machine, Turing.Paused -> "paused:" ^ machine.state
    | _, Turing.Limit -> "limit"
    | exception Turing.Error (line, message) -> Printf.sprintf "%d:%s" line message
  in
  let one_way = { Turing.standard with one_way = true } in
  let choices = { Turing.standard with nondeterministic = true } in
  check_text "precise rules first"
    (result [ "* * x * halt"; "0 a y * halt"; "0 * z * halt" ] "a") "halt:y";
  check_text "state before symbol" (result [ "* a x * halt"; "0 * z * halt" ] "a") "halt:z";
  check_text "no rule" (result [ "0 a b r 1" ] "a") "1:b";
  check_text "no change" (result [ "0 b c * halt"; "* a * r *" ] "aab") "halt:aac";
  check_text "head position" (result [ "0 * x * halt" ] "ab*cd") "halt:abxd";
  check_text "spaces are blanks" (result [ "0 _ - * halt" ] "a* b") "halt:a-b";
  check_text "unicode symbols" (result [ "0 \xc3\xa8 \xe2\x86\x92 r 0" ] "\xc3\xa8\xc3\xa8")
    "0:\xe2\x86\x92\xe2\x86\x92";
  check_text "breakpoint" (result [ "0 * * r 1 !"; "1 * * r halt" ] "a") "paused:1";
  check_text "endless" (result [ "0 * * r 0" ] "") "limit";
  check_text "left edge" (result ~options:one_way [ "0 a b l 1"; "1 b c * halt" ] "a") "halt:c";
  check_text "no left edge" (result [ "0 a b l 1"; "1 _ c * halt" ] "a") "halt:cb";
  check_text "comments" (result [ "; title"; ""; "0\ta b * halt ; note\r" ] "a") "halt:b";
  check_text "missing part" (result [ ""; "0 a b r" ] "")
    "2:a rule needs five parts: state, read, write, direction, next state";
  check_text "long symbol" (result [ "0 ab b r 1" ] "") "1:\"ab\" is not a single symbol";
  check_text "direction" (result [ "0 a b up 1" ] "")
    "1:the direction must be l, r or *, not \"up\"";
  check_text "repeated rule" (result [ "0 a b r 1"; "0 a c r 1" ] "")
    "2:line 1 already has a rule for this state and symbol";
  check_text "wrong choice avoided"
    (result ~options:choices [ "0 a b * halt-reject"; "0 a c * 1"; "1 c d * halt" ] "a") "halt:d";
  check_text "endless choices end" (result ~options:choices [ "0 _ _ * 0" ] "") "0:"

let () =
  test_machines ();
  test_bytecode ();
  test_from_logic ();
  test_turing_rules ();
  test_constants ();
  test_syntax ();
  test_simplify ();
  test_random ();
  test_sat ();
  test_commands ();
  Printf.printf "%d/%d checks passed\n" (!total - !failures) !total;
  if !failures > 0 then exit 1
