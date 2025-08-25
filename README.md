# L4 Partial Evaluator

State of the project as handed in 15/08-2025.

See also `thesis.pdf`

## How to use
To build: `stack build`  
To test: `stack test`

To run examples from project directory:

    cat examples/specMul.l4s | stack run

## Running lfpe
Running the executable brings you to a simple prompt. To start off, load a L4 program:

```
>>> load tests/programs/arithm.l4
Loaded with functions:
Mul1: u -> u <=> u
Mul2: u, u -> Ø <=> u
Mul3: u, u -> Ø <=> u
```
To call functions, either use `call` command or an instruction.
Instruction-based invokation is the only way to uncall right now.

```
>>> call Mul2 [] [2, 5]
$ [10]

>>> |> call Mul2 2:u 5:u |> x:u
$ [10]

>>> x:u |> uncall Mul2 2:u 5:u |>
$ []
```

To print a function, use `print`. To specialize a function, use `spec fname var
= val`

```
>>> print Mul2
function Mul2 x:u y:u

Begin |> 0:0
0:u |> + y:u |> i1:u
0:0 0:u i1:u |> Mul

Mul Recur |> mrIn:b acc:u i:u
mrIn:b |> = i:u y:u |> 1:b
0:b |> = i:u 0:u |> mrOut:b
mrOut:b acc:u i:u |> Loop Exit

Loop |> 0:0 acc2:u i3:u
acc2:u |> + x:u |> acc3:u
i3:u |> - 1:u |> i4:u
0:0 acc3:u i4:u |> Recur

Exit |> 0:0 result:u 0:u
0:0 result:u |> End

>>> spec Mul2 y = 3
function SpecMul2 x:u

Begin |> 0:0
0:u |> + 0:u |> acc:u
acc:u |> + x:u |> acc3:u
acc3:u |> + x:u |> acc3_1:u
acc3_1:u |> + x:u |> acc3_2:u
acc3_2:u |> + 0:u |> result:u
0:0 result:u |> End
```

