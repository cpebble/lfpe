module AST where

data LType = U64 | Bool | Char | Pointer | Null
  deriving (Show, Eq)

data LVal a = Imm a | CVar String
  deriving (Show, Eq)

data Predef
  = Plus
  | Minus
  | RotateL
  | RotateR
  | Xor
  | And
  | Not
  | Lt
  | Eq
  | MSwap
  | Alloc
  | Free
  deriving (Show, Eq)

data LOp
  = PD Predef
  | Call String
  | UnCall String
  deriving (Show, Eq)

data LInstr a = Instr
  { op :: LOp,
    args_read :: LArgList a,
    args_consumed :: LArgList a,
    args_produced :: LArgList a
  }
  deriving (Show, Eq)

data LBlock a = Block
  { entry :: ([Label], LArgList a),
    instructions :: [LInstr a],
    exit :: ([Label], LArgList a)
  }
  deriving (Show, Eq)

type LFunc a = (Label, LArgList a, [LBlock a])

data FunType = FType
  { fargs_read :: [LType],
    fargs_consumed :: [LType],
    fargs_produced :: [LType]
  }
  deriving (Show, Eq)

type LProgram a = [LFunc a]

type LArgList a = [(LVal a, LType)]

type ParseVal a = (LVal a, LType)

type Label = String
