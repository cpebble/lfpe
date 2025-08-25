module Predefs where

import AST
import Text.ParserCombinators.Parsec

predefNames =
  [ "+",
    "-",
    "<<",
    ">>",
    "XOR",
    "AND",
    "NOT",
    "<",
    "=",
    "mswap",
    "alloc",
    "free"
  ]


readPredef :: String -> Maybe Predef
readPredef "+" = Just Plus
readPredef "-" = Just Minus
readPredef "<<" = Just RotateL
readPredef ">>" = Just RotateR
readPredef "XOR" = Just Xor
readPredef "AND" = Just And
readPredef "NOT" = Just Not
readPredef "<" = Just Lt
readPredef "=" = Just Eq
readPredef "mswap" = Just MSwap
readPredef "alloc" = Just Alloc
readPredef "free" = Just Free
readPredef _ = Nothing

showPredef :: Predef -> String
showPredef Plus = "+"
showPredef Minus = "-"
showPredef RotateL = "<<"
showPredef RotateR = ">>"
showPredef Xor = "XOR"
showPredef And = "AND"
showPredef Not = "NOT"
showPredef Lt = "<"
showPredef Eq = "="
showPredef MSwap = "mswap"
showPredef Alloc = "alloc"
showPredef Free = "free"

predefType :: Predef -> FunType
predefType Plus =
  FType
    { fargs_read = [U64],
      fargs_consumed = [U64],
      fargs_produced = [U64]
    }
predefType Minus =
  FType
    { fargs_read = [U64],
      fargs_consumed = [U64],
      fargs_produced = [U64]
    }
predefType RotateL =
  FType
    { fargs_read = [],
      fargs_consumed = [U64],
      fargs_produced = [U64]
    }
predefType RotateR =
  FType
    { fargs_read = [],
      fargs_consumed = [U64],
      fargs_produced = [U64]
    }
predefType Xor =
  FType
    { fargs_read = [U64],
      fargs_consumed = [U64],
      fargs_produced = [U64]
    }
predefType And =
  FType
    { fargs_read = [U64, U64],
      fargs_consumed = [U64],
      fargs_produced = [U64]
    }
predefType Not =
  FType
    { fargs_read = [],
      fargs_consumed = [U64],
      fargs_produced = [U64]
    }
predefType Lt =
  FType
    { fargs_read = [U64, U64],
      fargs_consumed = [Bool],
      fargs_produced = [Bool]
    }
predefType Eq =
  FType
    { fargs_read = [U64, U64],
      fargs_consumed = [Bool],
      fargs_produced = [Bool]
    }
predefType MSwap =
  FType
    { fargs_read = [Pointer, U64],
      fargs_consumed = [U64],
      fargs_produced = [U64]
    }
predefType Alloc =
  FType
    { fargs_read = [],
      fargs_consumed = [U64],
      fargs_produced = [Pointer]
    }
predefType Free =
  FType
    { fargs_read = [],
      fargs_consumed = [Pointer],
      fargs_produced = [U64]
    }
