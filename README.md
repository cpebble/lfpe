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

There are several different settings defined:

```haskell
data SpecOptions = SPOpts
  { -- \| Whether to output debug information
    _debugtrace :: Bool,
    -- \| Whether to run `inv . spec . inv . spec $ f`
    _specBothWays :: Bool,
    -- \| Whether to let inversion affect divisions
    _divMultiPass :: Bool,
    -- \| Allow invalid jumps to exist
    _allowInvalidJumps :: Bool,
    -- \| To avoid uncaught loops
    _maxNewVals :: Int,
    -- \| Whether to run JumpElimination
    _doJumpElim :: Bool,
    -- \| Whether to run Name Cleanup
    _doNameCleanup :: Bool
  }
```
These can be changed on the fly using `set` for easy comparison/debugging:  
Note: The options are the same as above, without underscore
```
>>> set doJumpElim off
>>> spec Mul2 y = 3
function SpecMul2 x:u

Begin |> 0:0
0:0 0:u 3:u |> Mul

Mul |> 0:b acc:u 3:u
0:b acc:u 3:u |> Loop

Loop |> 0:0 acc2:u 3:u
acc2:u |> + x:u |> acc3:u
0:0 acc3:u 2:u |> Recur

Recur |> 0:b acc_1:u 2:u
0:b acc_1:u 2:u |> Loop_1

... {- More jumping -}

Recur_2 |> 0:b acc_3:u 0:u
0:b acc_3:u 0:u |> Exit

Exit |> 0:0 result:u 0:u
0:0 result:u |> End
```
