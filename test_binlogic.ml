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

let () =
  test_constants ();
  test_syntax ();
  test_simplify ();
  test_random ();
  test_sat ();
  test_commands ();
  Printf.printf "%d/%d checks passed\n" (!total - !failures) !total;
  if !failures > 0 then exit 1
