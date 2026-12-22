# BinLogic

A tool for boolean logic, written in OCaml with no dependencies. It evaluates and simplifies expressions, prints truth tables, compares two expressions and finds values that make an expression true.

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

## Build and run

With OCaml 4.14 or later:

```
ocamlc -o bool_tool logic.ml commands.ml bool_tool.ml
./bool_tool
```

With [dune](https://dune.build/), use `dune exec ./bool_tool.exe`. Arguments run a single command and exit:

```
./bool_tool "simplify a or not a and b"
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

## How it works

- `simplify`, `dnf` and `cnf` use the Quine-McCluskey method and accept up to 10 variables. When several terms could complete the result, the choice is greedy, so it is always equivalent but not always the shortest possible.
- `sat`, `valid` and `equal` have no fixed limit on variables. They convert the expression with the Tseitin encoding and search with the DPLL algorithm. Hard expressions can still take a long time.

| File | Content |
|---|---|
| `logic.ml` | expressions and algorithms |
| `commands.ml` | commands |
| `bool_tool.ml` | interactive tool and command line |
| `test_binlogic.ml` | tests |

## Tests

```
dune test
```

The tests compare every transformation with the truth table on 300 random expressions.
