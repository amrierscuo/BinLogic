# BinLogic

A tool for boolean logic, written in OCaml with no dependencies. It evaluates and simplifies expressions, prints truth tables, compares two expressions and finds values that make an expression true. It also runs Turing machines, and can build one from an expression.

The same code runs in the browser: https://amrierscuo.github.io/BinLogic/

```
> a and b or not a and c or b and c
Simplified: not a and c or a and b
True when a=0, b=1, c=1
False when a=0, b=0, c=0
> equal not (a and b) , not a or not b
Equivalent
> table a -> b
a b | a -> b
----+--
0 0 | 1
0 1 | 1
1 0 | 0
1 1 | 1
```

## Install

The [page](https://amrierscuo.github.io/BinLogic/) needs no installation. To use it offline, download [binlogic.zip](https://amrierscuo.github.io/BinLogic/binlogic.zip), extract it and open `index.html`.

The command line tool needs only OCaml 4.14 or later, and [dune](https://dune.build/) to build it. There are no libraries to add.

| System | Command |
|---|---|
| Ubuntu, Debian | `sudo apt install ocaml ocaml-dune` |
| macOS | `brew install ocaml dune` |
| Windows | `winget install OCaml.opam`, then in a new terminal `opam init -y` and `opam install -y dune` |

On Windows `opam init` also downloads and builds OCaml, which takes a while. There, put `opam exec --` before the `dune` commands below.

```
git clone https://github.com/amrierscuo/BinLogic
cd BinLogic
dune build
dune exec ./bool_tool.exe
```

To run a single command, add it after `--`:

```
dune exec ./bool_tool.exe -- "simplify a or not a and b"
```

The examples below call the program `./bool_tool`. To get a file with that name, without dune:

```
ocamlc -o bool_tool logic.ml turing.ml commands.ml bytecode.ml bool_tool.ml
```

## Commands

| Command | Result |
|---|---|
| `E` | value of the expression, or its simplified form with examples |
| `table E` | truth table |
| `simplify E` | a shorter equivalent expression |
| `dnf E` | sum of products |
| `cnf E` | product of sums |
| `sat E` | values that make `E` true, if any |
| `valid E` | whether `E` is always true, or a counterexample |
| `equal E , F` | whether the two are equivalent, or values where they differ |
| `turing E` | a Turing machine that computes `E` |
| `name = E` | use a name for an expression |
| `defs`, `clear` | list or forget the names |
| `help`, `exit` | |

## Syntax

| Operator | Also written | Example |
|---|---|---|
| `not` | `!` `~` | `not a` |
| `and` | `&` `&&` | `a and b` |
| `xor` | `^` | `a xor b` |
| `or` | `\|` `\|\|` | `a or b` |
| `->` | `implies` | `a -> b` |
| `<->` | `equiv` | `a <-> b` |

The table goes from the tightest operator to the loosest. `->` groups to the right. The constants are `One` and `Zero`, also written `true`, `false`, `1` and `0`. Operators and constants ignore case, variable names do not.

The operator can also come first, as in `And (Not Zero) One`.

## Turing machines

A program has one rule per line: `state read write direction next`. This one adds one to a binary number:

```
0 _ _ l add      ; the end of the number: go back
0 * * r 0
add 1 0 l add    ; carry
add * 1 * halt
```

- The direction is `l`, `r`, or `*` to stay.
- `_` is a blank cell.
- `*` matches any state or symbol. As the symbol to write or the next state, it means no change.
- `!` at the end of a rule pauses the machine after it.
- `;` starts a comment.

The machine starts in state `0` and stops in any state that begins with `halt`. Run a program from a file with its input:

```
./bool_tool --machine add.txt 1011
```

`turing E` reads the values of the variables from the tape, in alphabetical order, and leaves the result there:

```
./bool_tool "turing a xor b" > xor.txt
./bool_tool --machine xor.txt 10
```

The page adds step by step execution, undo, a tape that ends on the left, nondeterministic machines and links that contain the program. The rule syntax is that of [Anthony Morphett's simulator](https://morphett.info/turing/turing.html), so programs written for it can be pasted here. The code, the examples and the page are separate work.

### Build the page

Only the page needs `js_of_ocaml`: `sudo apt install js-of-ocaml libjs-of-ocaml-dev`, or `opam install js_of_ocaml`. Without it, `dune build` skips the page and builds the rest.

```
dune build --profile release ./web/web.bc.js
mkdir site
cp web/index.html web/aero.css web/app.js site/
cp _build/default/web/web.bc.js site/binlogic.js
```

Then open `site/index.html`. It works offline and needs no server.

## Hello world in bytecode

`demo/hello.byte` is an OCaml program written byte by byte, with no source code and no compiler. It is 207 bytes long: 14 instructions of the OCaml virtual machine, the names of the three functions they call, and the text to print.

```
./bool_tool --bytecode demo/hello.byte
```

The Demo tab of the page shows what every byte means and runs the program one instruction at a time. It can also open and save bytecode files, but only runs simple ones, without functions or jumps.

The file runs with the `ocamlrun` of OCaml 5.4. The last 12 bytes name the version, so for another one replace them:

```
(head -c 195 demo/hello.byte; ocamlrun -M | tr -d '\n') > hello.byte
ocamlrun hello.byte
```

## How it works

- `simplify`, `dnf` and `cnf` use the Quine-McCluskey method and accept up to 10 variables. When several terms could complete the result, the choice is greedy, so it is always equivalent but not always the shortest possible.
- `sat`, `valid` and `equal` have no fixed limit on variables. They convert the expression with the Tseitin encoding and search with the DPLL algorithm. Hard expressions can still take a long time.

| File | Content |
|---|---|
| `logic.ml` | expressions and algorithms |
| `turing.ml` | Turing machines |
| `machines.ml` | example programs |
| `bytecode.ml` | reader and virtual machine for simple bytecode files |
| `demo/hello.byte` | hello world in bytecode |
| `commands.ml` | commands |
| `bool_tool.ml` | interactive tool and command line |
| `web` | page |
| `test_binlogic.ml` | tests |

## Tests

```
dune test
```

The tests compare every transformation with the truth table on 300 random expressions. They also build Turing machines from expressions and check their results on every input.
