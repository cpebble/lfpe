{-# LANGUAGE FlexibleInstances #-}

module Evaluator.Defs where

import AST
import Control.Monad.Writer (tell)
import Printer (Printable, pFun, pprint)
import qualified Printer as P
import Text.Printf
import Util

type ProgType = Int

data InterpException = RuntimeError String | NotImplementedError String | InterpreterError String | IndexError String

showException (RuntimeError errmsg) = "RuntimeError: " ++ errmsg
showException (NotImplementedError errmsg) = "Not Currently implemented: " ++ errmsg
showException (InterpreterError errmsg) = "InterpreterError: " ++ errmsg
showException (IndexError errmsg) = "IndexError: " ++ errmsg

instance Show InterpException where
  show = showException

data StackFrame = SF
  { _vt :: Store ProgType,
    _fun :: LFunc ProgType,
    _caller :: Maybe (LInstr ProgType)
  }
  deriving (Show)

-- An allocated block of memory
-- Note: If precision is important, BS should be used
--       for this project, everything is 64-bit aligned, and this is simpler
-- Note2: This makes swapping O(n) not O(1)
data MemBlock = MemBlock
  { block :: [Int],
    size :: Int
  }
  deriving (Show)

-- Main State and evaluator definitions
data EvalState = ES
  { vtable :: Store ProgType,
    ftable :: Store (LFunc ProgType),
    iftable :: Store (LFunc ProgType),
    memory :: [(Int, MemBlock)],
    function :: LFunc ProgType,
    stack :: [StackFrame],
    curInstruction :: Maybe (LInstr ProgType),
    curBlock :: [Label]
  }
  deriving (Show)

instance Printable EvalState where
  pFun
    ES
      { vtable = vtable,
        curInstruction = inst
      } = do
      tell "State {\n"
      tell "\tVTable :: " >> pFun vtable >> tell "\n"
      tell "\tCurrent Instruction: "
      case inst of
        Just inst -> pFun inst
        Nothing -> tell "N/a"
      tell "\n"
      tell "}"

instance Printable ProgType where
  pFun pt = tell $ printf "%d" pt

defaultEvalState :: EvalState
defaultEvalState =
  ES
    { vtable = [],
      ftable = [],
      iftable = [],
      memory = [],
      function = ("Initial", [], []),
      stack = [],
      curInstruction = Nothing,
      curBlock = ["PreInit"]
    }
