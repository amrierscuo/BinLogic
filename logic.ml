(* Boolean expressions: parsing, printing, simplification and satisfiability. *)

type expr =
  | One
  | Zero
  | Var of string
  | Not of expr
  | And of expr * expr
  | Or of expr * expr
  | Xor of expr * expr
  | Implies of expr * expr
  | Equiv of expr * expr

exception Error of string

let fail message = raise (Error message)

(* ---- Evaluation ---- *)

let rec eval lookup e =
  match e with
  | One -> true
  | Zero -> false
  | Var name -> lookup name
  | Not a -> not (eval lookup a)
  | And (a, b) -> eval lookup a && eval lookup b
  | Or (a, b) -> eval lookup a || eval lookup b
  | Xor (a, b) -> eval lookup a <> eval lookup b
  | Implies (a, b) -> not (eval lookup a) || eval lookup b
  | Equiv (a, b) -> eval lookup a = eval lookup b

(* Variable names, sorted and without duplicates. *)
let variables e =
  let rec collect names e =
    match e with
    | One | Zero -> names
    | Var name -> name :: names
    | Not a -> collect names a
    | And (a, b) | Or (a, b) | Xor (a, b) | Implies (a, b) | Equiv (a, b) ->
      collect (collect names a) b
  in
  List.sort_uniq compare (collect [] e)

let rec size e =
  match e with
  | One | Zero | Var _ -> 1
  | Not a -> 1 + size a
  | And (a, b) | Or (a, b) | Xor (a, b) | Implies (a, b) | Equiv (a, b) ->
    1 + size a + size b

(* ---- Printing ---- *)

(* Parentheses appear only where precedence needs them. *)
let to_string e =
  let rec print level e =
    let wrap own text = if own < level then "(" ^ text ^ ")" else text in
    match e with
    | One -> "One"
    | Zero -> "Zero"
    | Var name -> name
    | Not a -> wrap 6 ("not " ^ print 6 a)
    | And (a, b) -> wrap 5 (print 5 a ^ " and " ^ print 6 b)
    | Xor (a, b) -> wrap 4 (print 4 a ^ " xor " ^ print 5 b)
    | Or (a, b) -> wrap 3 (print 3 a ^ " or " ^ print 4 b)
    | Implies (a, b) -> wrap 2 (print 3 a ^ " -> " ^ print 2 b)
    | Equiv (a, b) -> wrap 1 (print 1 a ^ " <-> " ^ print 2 b)
  in
  print 1 e

(* ---- Parsing ---- *)

type token =
  | Constant of expr
  | Name of string
  | Negation
  | Operator of string
  | Open
  | Close
  | End

let is_letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_name_char c = is_letter c || (c >= '0' && c <= '9') || c = '\''

let word_token word =
  match String.lowercase_ascii word with
  | "one" | "true" -> Constant One
  | "zero" | "false" -> Constant Zero
  | "not" -> Negation
  | ("and" | "or" | "xor" | "implies" | "equiv") as name -> Operator name
  | _ -> Name word

let is_variable_name word =
  word <> "" && is_letter word.[0]
  && (match word_token word with Name _ -> true | _ -> false)
  && (let valid = ref true in
      String.iter (fun c -> if not (is_name_char c) then valid := false) word;
      !valid)

let symbols =
  [ ("<->", Operator "equiv"); ("->", Operator "implies");
    ("&&", Operator "and"); ("&", Operator "and");
    ("||", Operator "or"); ("|", Operator "or");
    ("^", Operator "xor"); ("!", Negation); ("~", Negation);
    ("(", Open); (")", Close); ("1", Constant One); ("0", Constant Zero) ]

(* Each token carries its text and its column, used in error messages. *)
let tokenize input =
  let length = String.length input in
  let starts_with symbol i =
    i + String.length symbol <= length
    && String.sub input i (String.length symbol) = symbol
  in
  let rec word_end i = if i < length && is_name_char input.[i] then word_end (i + 1) else i in
  let rec scan i tokens =
    if i >= length then List.rev ((End, "", length + 1) :: tokens)
    else
      match input.[i] with
      | ' ' | '\t' | '\r' | '\n' -> scan (i + 1) tokens
      | c when is_letter c ->
        let stop = word_end i in
        let word = String.sub input i (stop - i) in
        scan stop ((word_token word, word, i + 1) :: tokens)
      | c ->
        (match List.find_opt (fun (symbol, _) -> starts_with symbol i) symbols with
         | Some (symbol, token) ->
           scan (i + String.length symbol) ((token, symbol, i + 1) :: tokens)
         | None -> fail (Printf.sprintf "unexpected \"%c\" at column %d" c (i + 1)))
  in
  scan 0 []

let build operator a b =
  match operator with
  | "and" -> And (a, b)
  | "or" -> Or (a, b)
  | "xor" -> Xor (a, b)
  | "implies" -> Implies (a, b)
  | _ -> Equiv (a, b)

(* From the loosest to the tightest operator. *)
let precedence operator =
  match operator with
  | "equiv" -> 1
  | "implies" -> 2
  | "or" -> 3
  | "xor" -> 4
  | _ -> 5

let parse input =
  let tokens = ref (tokenize input) in
  let peek () = match !tokens with token :: _ -> token | [] -> (End, "", 0) in
  let advance () = match !tokens with _ :: rest -> tokens := rest | [] -> () in
  let unexpected () =
    match peek () with
    | End, _, _ -> fail "the expression is incomplete"
    | _, text, column -> fail (Printf.sprintf "unexpected \"%s\" at column %d" text column)
  in
  let rec operand () =
    match peek () with
    | Constant e, _, _ -> advance (); e
    | Name name, _, _ -> advance (); Var name
    | Negation, _, _ -> advance (); Not (operand ())
    | Operator operator, _, _ ->
      (* Operator first, as in "And One Zero". *)
      advance ();
      let a = operand () in
      let b = operand () in
      build operator a b
    | Open, _, _ ->
      advance ();
      let e = infix 1 in
      (match peek () with
       | Close, _, _ -> advance (); e
       | End, _, _ -> fail "a closing parenthesis is missing"
       | _ -> unexpected ())
    | (Close | End), _, _ -> unexpected ()
  and infix level =
    let rec extend left =
      match peek () with
      | Operator operator, _, _ when precedence operator >= level ->
        advance ();
        let own = precedence operator in
        (* "->" groups to the right, the others to the left. *)
        let right = infix (if operator = "implies" then own else own + 1) in
        extend (build operator left right)
      | _ -> left
    in
    extend (operand ())
  in
  let e = infix 1 in
  match peek () with
  | End, _, _ -> e
  | _ -> unexpected ()

(* ---- Algebraic rules ---- *)

let negate e =
  match e with
  | One -> Zero
  | Zero -> One
  | Not a -> a
  | _ -> Not e

let opposite a b = a = negate b || b = negate a

(* Remove constants, double negations, repeated and opposite operands. *)
let rec reduce e =
  match e with
  | One | Zero | Var _ -> e
  | Not a -> negate (reduce a)
  | And (a, b) ->
    (match reduce a, reduce b with
     | Zero, _ | _, Zero -> Zero
     | One, e | e, One -> e
     | a, b -> if a = b then a else if opposite a b then Zero else And (a, b))
  | Or (a, b) ->
    (match reduce a, reduce b with
     | One, _ | _, One -> One
     | Zero, e | e, Zero -> e
     | a, b -> if a = b then a else if opposite a b then One else Or (a, b))
  | Xor (a, b) ->
    (match reduce a, reduce b with
     | Zero, e | e, Zero -> e
     | One, e | e, One -> negate e
     | a, b -> if a = b then Zero else if opposite a b then One else Xor (a, b))
  | Implies (a, b) ->
    (match reduce a, reduce b with
     | Zero, _ | _, One -> One
     | One, e -> e
     | e, Zero -> negate e
     | a, b -> if a = b then One else if opposite a b then b else Implies (a, b))
  | Equiv (a, b) ->
    (match reduce a, reduce b with
     | One, e | e, One -> e
     | Zero, e | e, Zero -> negate e
     | a, b -> if a = b then One else if opposite a b then Zero else Equiv (a, b))

let rec substitute definitions e =
  let sub = substitute definitions in
  match e with
  | One | Zero -> e
  | Var name -> (match List.assoc_opt name definitions with Some value -> value | None -> e)
  | Not a -> Not (sub a)
  | And (a, b) -> And (sub a, sub b)
  | Or (a, b) -> Or (sub a, sub b)
  | Xor (a, b) -> Xor (sub a, sub b)
  | Implies (a, b) -> Implies (sub a, sub b)
  | Equiv (a, b) -> Equiv (sub a, sub b)

(* ---- Truth tables ---- *)

let max_table_variables = 10

let table_variables e =
  let names = variables e in
  if List.length names > max_table_variables then
    fail (Printf.sprintf "this works with up to %d variables" max_table_variables);
  names

(* Row number [row] read as binary digits, with the first variable on the left. *)
let assignment names row =
  let last = List.length names - 1 in
  List.mapi (fun i name -> (name, row land (1 lsl (last - i)) <> 0)) names

let truth_table e =
  let names = table_variables e in
  List.init (1 lsl List.length names) (fun row ->
      let values = assignment names row in
      (values, eval (fun name -> List.assoc name values) e))

(* ---- Normal forms, with the Quine-McCluskey method ---- *)

(* An implicant is a pair (value, mask): the bits set in mask are ignored. *)
let covers (value, mask) row = row land lnot mask = value

let prime_implicants count rows =
  let rec merge current primes =
    if Hashtbl.length current = 0 then primes
    else begin
      let next = Hashtbl.create 64 and merged = Hashtbl.create 64 in
      Hashtbl.iter
        (fun (value, mask) () ->
          for i = 0 to count - 1 do
            let bit = 1 lsl i in
            let partner = (value lor bit, mask) in
            if value land bit = 0 && mask land bit = 0 && Hashtbl.mem current partner then begin
              Hashtbl.replace merged (value, mask) ();
              Hashtbl.replace merged partner ();
              Hashtbl.replace next (value, mask lor bit) ()
            end
          done)
        current;
      let primes =
        Hashtbl.fold
          (fun implicant () primes ->
            if Hashtbl.mem merged implicant then primes else implicant :: primes)
          current primes
      in
      merge next primes
    end
  in
  let start = Hashtbl.create 64 in
  List.iter (fun row -> Hashtbl.replace start (row, 0) ()) rows;
  List.sort compare (merge start [])

let rec count_bits n = if n = 0 then 0 else (n land 1) + count_bits (n lsr 1)

(* Essential implicants first, then the one that covers most of what is left.
   The result is always correct and usually, but not always, the shortest. *)
let choose_cover primes rows =
  let essential =
    List.filter_map
      (fun row ->
        match List.filter (fun prime -> covers prime row) primes with
        | [ prime ] -> Some prime
        | _ -> None)
      rows
  in
  let uncovered chosen rows =
    List.filter (fun row -> not (List.exists (fun prime -> covers prime row) chosen)) rows
  in
  let score rows (value, mask) =
    (List.length (List.filter (covers (value, mask)) rows), count_bits mask)
  in
  let rec complete chosen rows =
    match rows, primes with
    | [], _ | _, [] -> chosen
    | _, first :: others ->
      let pick best prime = if score rows prime > score rows best then prime else best in
      let best = List.fold_left pick first others in
      complete (best :: chosen) (uncovered [ best ] rows)
  in
  let essential = List.sort_uniq compare essential in
  let chosen = complete essential (uncovered essential rows) in
  (* Drop any implicant that the others make unnecessary. *)
  List.fold_left
    (fun kept prime ->
      let others = List.filter (fun other -> other <> prime) kept in
      if uncovered others rows = [] then others else kept)
    chosen chosen
  |> List.sort compare

(* The products whose sum is [e]; each product is a list of (variable, value). *)
let products e =
  let names = table_variables e in
  let count = List.length names in
  let rows =
    List.filter
      (fun row ->
        let values = assignment names row in
        eval (fun name -> List.assoc name values) e)
      (List.init (1 lsl count) (fun row -> row))
  in
  choose_cover (prime_implicants count rows) rows
  |> List.map (fun (value, mask) ->
         List.filter
           (fun (name, _) -> not (List.assoc name (assignment names mask)))
           (assignment names value))
  |> List.sort compare

let join combine empty items =
  match items with
  | [] -> empty
  | first :: rest -> List.fold_left combine first rest

let conjunction = join (fun a b -> And (a, b)) One
let disjunction = join (fun a b -> Or (a, b)) Zero
let literal (name, value) = if value then Var name else Not (Var name)

let dnf e =
  disjunction (List.map (fun product -> conjunction (List.map literal product)) (products e))

(* By De Morgan, the clauses of [e] are the negated products of [Not e]. *)
let cnf e =
  let clause product = disjunction (List.map (fun (name, value) -> literal (name, not value)) product) in
  conjunction (List.map clause (products (Not e)))

let simplify e =
  let shorter best other = if size other < size best then other else best in
  List.fold_left shorter (reduce e) [ dnf e; cnf e ]

(* ---- Satisfiability: Tseitin encoding and the DPLL algorithm ---- *)

(* Clauses are lists of non-zero integers; a negative number is a negated variable. *)
let encode names e =
  let clauses = ref [] in
  let next = ref (List.length names) in
  let add clause = clauses := clause :: !clauses in
  let fresh () = incr next; !next in
  let numbers = List.mapi (fun i name -> (name, i + 1)) names in
  let rec encode_expr e =
    match e with
    | One -> let c = fresh () in add [ c ]; c
    | Zero -> - (encode_expr One)
    | Var name -> List.assoc name numbers
    | Not a -> - (encode_expr a)
    | And (a, b) ->
      let a = encode_expr a in
      let b = encode_expr b in
      let c = fresh () in
      add [ -c; a ]; add [ -c; b ]; add [ c; -a; -b ];
      c
    | Or (a, b) -> - (encode_expr (And (Not a, Not b)))
    | Implies (a, b) -> - (encode_expr (And (a, Not b)))
    | Xor (a, b) ->
      let a = encode_expr a in
      let b = encode_expr b in
      let c = fresh () in
      add [ -c; a; b ]; add [ -c; -a; -b ]; add [ c; -a; b ]; add [ c; a; -b ];
      c
    | Equiv (a, b) -> - (encode_expr (Xor (a, b)))
  in
  let root = encode_expr e in
  [ root ] :: !clauses

(* Make [l] true. None means that a clause can no longer be satisfied. *)
let assign l clauses =
  let rec go kept clauses =
    match clauses with
    | [] -> Some kept
    | clause :: rest when List.mem l clause -> go kept rest
    | clause :: rest ->
      (match List.filter (fun other -> other <> - l) clause with
       | [] -> None
       | clause -> go (clause :: kept) rest)
  in
  go [] clauses

let rec solve clauses model =
  let try_literal l =
    match assign l clauses with
    | None -> None
    | Some clauses -> solve clauses (l :: model)
  in
  match List.find_opt (fun clause -> List.length clause = 1) clauses, clauses with
  | Some (l :: _), _ -> try_literal l
  | _, (l :: _) :: _ ->
    (match try_literal l with
     | None -> try_literal (- l)
     | found -> found)
  | _, [] :: _ -> None
  | _, [] -> Some model

(* Values that make [e] true, if there are any. *)
let satisfy e =
  let names = variables e in
  match solve (encode names (reduce e)) [] with
  | None -> None
  | Some model -> Some (List.mapi (fun i name -> (name, List.mem (i + 1) model)) names)

(* Values for which the two expressions differ, if there are any. *)
let difference a b = satisfy (Xor (a, b))
