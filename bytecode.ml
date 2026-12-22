(* Reads an OCaml bytecode file, the kind that ocamlrun runs, and executes it one
   instruction at a time. It knows the few instructions that a program without jumps
   and functions needs. *)

exception Error of string

let error format = Printf.ksprintf (fun message -> raise (Error message)) format

type value = Int of int | Text of string | Channel of int | Block of value array

type instruction =
  | Acc of int
  | Push
  | Pop of int
  | Const of int
  | Get_global of int
  | C_call of int * int  (* number of arguments, primitive *)
  | Stop

(* A piece of the file and what it means. *)
type row = { section : string; bytes : string; meaning : string }

type program =
  { code : instruction array; primitives : string array; globals : value array; rows : row list }

type machine =
  { program : program;
    pc : int;  (* index in the code *)
    accumulator : value;
    stack : value list;
    buffer : string;  (* written, but not sent out yet *)
    output : string;
    steps : int }

let rec show = function
  | Int n -> string_of_int n
  | Text text -> Printf.sprintf "%S" text
  | Channel n -> Printf.sprintf "<channel %d>" n
  | Block values -> "[" ^ String.concat "; " (Array.to_list (Array.map show values)) ^ "]"

(* ---- Reading ---- *)

let slice text start length =
  if start < 0 || length < 0 || start > String.length text - length then error "the file is cut short";
  String.sub text start length

let big_endian text start = Int32.to_int (String.get_int32_be (slice text start 4) 0)

(* The header holds the magic number, the length and three sizes, 4 bytes each. *)
let header = 20

let read_value text =
  if String.length text < header || String.sub text 0 4 <> "\x84\x95\xA6\xBE" then
    error "the DATA section is not valid";
  let byte at = Char.code (slice text at 1).[0] in
  (* Returns the value and where the next one starts. *)
  let rec value at =
    match byte at with
    | code when code >= 0x80 ->
      let size = (code lsr 4) land 7 in
      let rec fields count at =
        if count = 0 then ([], at)
        else
          let first, at = value at in
          let rest, at = fields (count - 1) at in
          (first :: rest, at)
      in
      let values, at = fields size (at + 1) in
      (Block (Array.of_list values), at)
    | code when code >= 0x40 -> (Int (code land 0x3F), at + 1)
    | code when code >= 0x20 ->
      let length = code land 0x1F in
      (Text (slice text (at + 1) length), at + 1 + length)
    | 0x09 ->
      let length = byte (at + 1) in
      (Text (slice text (at + 2) length), at + 2 + length)
    | code -> error "the DATA section uses a kind of value that this demo does not know (%d)" code
  in
  let result, stop = value header in
  if stop <> String.length text then error "the DATA section is not valid";
  result

let get table index what =
  if index < 0 || index >= Array.length table then error "%s %d does not exist" what index;
  table.(index)

let read_code text primitives globals =
  if String.length text mod 4 <> 0 then error "the CODE section is not valid";
  let word at = Int32.to_int (String.get_int32_le (slice text at 4) 0) in
  let rec read at =
    if at = String.length text then []
    else
      let operand () = word (at + 4) in
      let call count =
        let name = get primitives (operand ()) "primitive" in
        (2, C_call (count, operand ()), Printf.sprintf "C_CALL%d  call %s" count name)
      in
      let words, instruction, meaning =
        match word at with
        | n when n >= 0 && n <= 7 -> (1, Acc n, Printf.sprintf "ACC%d  copy stack value %d" n n)
        | 9 -> (1, Push, "PUSH  put the accumulator on the stack")
        | 19 -> (2, Pop (operand ()), Printf.sprintf "POP %d" (operand ()))
        | 53 ->
          let value = get globals (operand ()) "global value" in
          (2, Get_global (operand ()), Printf.sprintf "GETGLOBAL %d  %s" (operand ()) (show value))
        | n when n >= 93 && n <= 97 -> call (n - 92)
        | n when n >= 99 && n <= 102 -> (1, Const (n - 99), Printf.sprintf "CONST%d" (n - 99))
        | 103 -> (2, Const (operand ()), Printf.sprintf "CONSTINT %d" (operand ()))
        | 143 -> (1, Stop, "STOP")
        | n -> error "this demo does not know instruction %d, at byte %d" n at
      in
      let row = { section = "CODE"; bytes = slice text at (4 * words); meaning } in
      (instruction, row) :: read (at + (4 * words))
  in
  read 0

let magic_length = 12

let load file =
  let size = String.length file in
  let magic = if size < magic_length then "" else String.sub file (size - magic_length) magic_length in
  if String.sub (magic ^ "         ") 0 9 <> "Caml1999X" then error "this is not an OCaml bytecode file";
  let count_at = size - magic_length - 4 in
  let count = big_endian file count_at in
  if count < 0 || count > 100 then error "the section table is not valid";
  let table_at = count_at - (8 * count) in
  let table =
    List.init count (fun i ->
        (slice file (table_at + (8 * i)) 4, big_endian file (table_at + (8 * i) + 4)))
  in
  (* The sections are one after the other, and end where the table starts. *)
  let total = List.fold_left (fun sum (_, length) -> sum + length) 0 table in
  let _, sections =
    List.fold_left
      (fun (at, sections) (name, length) -> (at + length, (name, slice file at length) :: sections))
      (table_at - total, []) table
  in
  let section name =
    match List.assoc_opt name sections with
    | Some text -> text
    | None -> error "the %s section is missing" name
  in
  let primitives =
    match List.rev (String.split_on_char '\000' (section "PRIM")) with
    | "" :: names -> List.rev names
    | _ -> error "the PRIM section is not valid"
  in
  let data = section "DATA" in
  let globals =
    match read_value data with
    | Block values -> values
    | _ -> error "the DATA section is not valid"
  in
  let code = read_code (section "CODE") (Array.of_list primitives) globals in
  let rows_of (name, text) =
    match name with
    | "CODE" -> List.map snd code
    | "PRIM" ->
      List.map (fun p -> { section = name; bytes = p ^ "\000"; meaning = p }) primitives
    | "DATA" ->
      [ { section = name; bytes = String.sub text 0 header; meaning = "header and sizes" };
        { section = name;
          bytes = String.sub text header (String.length text - header);
          meaning = show (Block globals) } ]
    | _ -> [ { section = name; bytes = text; meaning = "not used here" } ]
  in
  let index i (name, length) =
    { section = "INDEX";
      bytes = slice file (table_at + (8 * i)) 8;
      meaning = Printf.sprintf "%s is %d bytes long" name length }
  in
  let rows =
    List.concat_map rows_of (List.rev sections)
    @ List.mapi index table
    @ [ { section = "INDEX"; bytes = slice file count_at 4; meaning = Printf.sprintf "%d sections" count };
        { section = "INDEX"; bytes = magic; meaning = magic } ]
  in
  { code = Array.of_list (List.map fst code); primitives = Array.of_list primitives; globals; rows }

(* ---- Running ---- *)

let start program =
  { program; pc = 0; accumulator = Int 0; stack = []; buffer = ""; output = ""; steps = 0 }

let finished machine =
  machine.pc >= Array.length machine.program.code || machine.program.code.(machine.pc) = Stop

let rec drop count stack =
  match count, stack with
  | 0, _ -> stack
  | _, _ :: rest when count > 0 -> drop (count - 1) rest
  | _ -> error "the stack is empty"

let call machine name arguments =
  match name, arguments with
  | "caml_ml_open_descriptor_out", [ Int n ] -> { machine with accumulator = Channel n }
  | "caml_ml_output", [ Channel _; Text text; Int start; Int length ] ->
    let buffer = machine.buffer ^ slice text start length in
    { machine with accumulator = Int 0; buffer }
  | "caml_ml_output_char", [ Channel _; Int n ] ->
    let buffer = machine.buffer ^ String.make 1 (Char.chr (n land 255)) in
    { machine with accumulator = Int 0; buffer }
  | "caml_ml_flush", [ Channel _ ] ->
    { machine with accumulator = Int 0; output = machine.output ^ machine.buffer; buffer = "" }
  | _ -> error "this demo cannot call %s with these values" name

let step machine =
  if finished machine then machine
  else
    let next = { machine with pc = machine.pc + 1; steps = machine.steps + 1 } in
    match machine.program.code.(machine.pc) with
    | Acc n ->
      (match drop n machine.stack with
       | value :: _ -> { next with accumulator = value }
       | [] -> error "the stack is empty")
    | Push -> { next with stack = machine.accumulator :: machine.stack }
    | Pop n -> { next with stack = drop n machine.stack }
    | Const n -> { next with accumulator = Int n }
    | Get_global n -> { next with accumulator = machine.program.globals.(n) }
    | C_call (count, primitive) ->
      (* The first argument is the accumulator, the others leave the stack. *)
      let stack = drop (count - 1) machine.stack in
      let others = List.filteri (fun i _ -> i < count - 1) machine.stack in
      call { next with stack } machine.program.primitives.(primitive) (machine.accumulator :: others)
    | Stop -> machine

let rec run machine = if finished machine then machine else run (step machine)
