module Invert where

import AST

invert :: LFunc a -> LFunc a
invert f@(fname, fparams, blocks) =
  (fname, fparams, reverse . map invertBlock $ blocks)

invertBlock :: LBlock a -> LBlock a
invertBlock
  Block
    { entry = (inlabs, inargs),
      instructions = instrs,
      exit = (outlabs, outargs)
    } =
    let exit_ = (map invertLab inlabs, inargs)
        entry_ = (map invertLab outlabs, outargs)
     in Block
          { entry = entry_,
            instructions = reverse . map invertInstruction $ instrs,
            exit = exit_
          }
    where
      invertLab "Begin" = "End"
      invertLab "End" = "Begin"
      invertLab l = l

-- >>> invertBlock $ Block {entry = (["Begin"], [(Imm 0, Null), (CVar "n", U64)]), instructions = [], exit = (["Fib2"], [(Imm 0, Null), (Imm 0, U64), (Imm 1, U64), (CVar "n", U64)])}
-- Block {entry = (["Fib2"],[(Imm 0,Null),(Imm 0,U64),(Imm 1,U64),(CVar "n",U64)]), instructions = [], exit = (["End"],[(Imm 0,Null),(CVar "n",U64)])}

invertInstruction :: LInstr a -> LInstr a
invertInstruction
  Instr
    { op = op,
      args_read = ar,
      args_consumed = ac,
      args_produced = ap
    } =
    Instr
      { op = invertOp op,
        args_read = ar,
        args_produced = ac,
        args_consumed = ap
      }

invertOp :: LOp -> LOp
invertOp (PD pd) = PD $ invertPredef pd
invertOp (Call a) = UnCall a
invertOp (UnCall a) = Call a

invertPredef :: Predef -> Predef
invertPredef Plus = Minus
invertPredef Minus = Plus
invertPredef RotateL = RotateR
invertPredef RotateR = RotateL
invertPredef Xor = Xor
invertPredef And = And
invertPredef Not = Not
invertPredef Lt = Lt
invertPredef Eq = Eq
invertPredef MSwap = MSwap
invertPredef Alloc = Free
invertPredef Free = Alloc
