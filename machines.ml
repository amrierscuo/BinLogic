(* Example programs. *)

type example =
  { title : string; input : string; options : Turing.options; program : string }

let deterministic title input lines =
  { title; input; options = Turing.standard; program = String.concat "\n" lines }

let from_logic title text =
  let program, input = Turing.of_expression (Logic.parse text) in
  { title; input; options = Turing.standard; program }

let hello =
  deterministic "Hello world" ""
    [ "; Writes hello world on an empty tape.";
      "; Each state writes one letter and moves right.";
      "";
      "0 _ h r 1";
      "1 _ e r 2";
      "2 _ l r 3";
      "3 _ l r 4";
      "4 _ o r 5";
      "5 _ _ r 6      ; the space is a blank cell";
      "6 _ w r 7";
      "7 _ o r 8";
      "8 _ r r 9";
      "9 _ l r 10";
      "10 _ d * halt" ]

let palindrome =
  deterministic "Palindrome" "1001001"
    [ "; Accepts a word of 0s and 1s that reads the same both ways.";
      "";
      "; Erase the first digit and remember it in the state.";
      "0 0 _ r end-0";
      "0 1 _ r end-1";
      "0 _ _ * halt-accept";
      "";
      "; Go to the last digit.";
      "end-0 _ _ l match-0";
      "end-0 * * r end-0";
      "end-1 _ _ l match-1";
      "end-1 * * r end-1";
      "";
      "; It must be the same. A blank means the word is finished.";
      "match-0 0 _ l back";
      "match-0 1 1 * halt-reject";
      "match-0 _ _ * halt-accept";
      "match-1 1 _ l back";
      "match-1 0 0 * halt-reject";
      "match-1 _ _ * halt-accept";
      "";
      "back _ _ r 0";
      "back * * l back" ]

let increment =
  deterministic "Add one" "1011"
    [ "; Adds one to a binary number.";
      "";
      "0 _ _ l carry";
      "0 * * r 0";
      "";
      "carry 1 0 l carry";
      "carry 0 1 * halt";
      "carry _ 1 * halt" ]

let addition =
  deterministic "Binary addition" "1011+110"
    [ "; Moves the second number into the first, one unit at a time.";
      "";
      "0 _ _ l take";
      "0 * * r 0";
      "";
      "; Take one from the second number.";
      "take 1 0 l cross";
      "take 0 1 l take";
      "take + _ r erase       ; it was zero: finished";
      "";
      "cross + + l give";
      "cross * * l cross";
      "";
      "; Give it to the first number.";
      "give 1 0 l give";
      "give 0 1 r 0";
      "give _ 1 r 0";
      "";
      "erase _ _ * halt";
      "erase * _ r erase" ]

let parentheses =
  deterministic "Balanced parentheses" "(()())"
    [ "; Pairs each ) with the nearest ( on its left.";
      "";
      "0 ) x l open";
      "0 _ _ l leftover";
      "0 * * r 0";
      "";
      "open ( x r 0";
      "open _ _ * halt-reject";
      "open * * l open";
      "";
      "; Every ( must have been used.";
      "leftover x x l leftover";
      "leftover ( ( * halt-reject";
      "leftover _ _ * halt-accept" ]

let beaver =
  deterministic "Busy beaver" ""
    [ "; The four-state machine that writes the most 1s on a blank tape";
      "; before stopping: 13 of them, in 107 steps.";
      "";
      "0 _ 1 r b";
      "0 1 1 l b";
      "b _ 1 l 0";
      "b 1 _ l c";
      "c _ 1 r halt";
      "c 1 1 l d";
      "d _ 1 r d";
      "d 1 _ r 0" ]

let guess =
  { (deterministic "Guess where 101 is" "0010110"
       [ "; Nondeterministic: two rules share state 0 and symbol 1.";
         "; The machine follows the choices that lead to halt-accept.";
         "";
         "0 0 0 r 0";
         "0 1 1 r 0";
         "0 1 1 r one";
         "";
         "one 0 0 r zero";
         "zero 1 1 * halt-accept" ])
    with options = { Turing.standard with Turing.nondeterministic = true } }

let all =
  [ hello; from_logic "Logic: majority of three" "a and b or a and c or b and c";
    palindrome; increment; addition; parentheses; beaver; guess ]
