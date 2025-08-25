
{-# LANGUAGE FlexibleInstances #-}
--module Printer (printProg, printType, printArg, printArgList, printBlock, printFunc, printInstr) where
module Printer (printProg, pprint, ProgWriter, Printable(pFun)) where

import AST
import Control.Monad
import Control.Monad.Writer
import Predefs
import System.IO
import Text.Printf
import Util

type ProgWriter = Writer String ()

printContext = False

tellDbg x = Control.Monad.when printContext $ tell x

printArr :: ProgWriter
printArr = tell "|> "

printType :: LType -> String
printType Bool = "b"
printType Char = "c"
printType U64 = "u"
printType Pointer = "p"
printType Null = "0"

mPrintType :: LType -> ProgWriter
mPrintType t = tell $ printType t

printArg :: (Show a) => (LVal a, LType) -> ProgWriter
printArg (Imm c, ltyp) = do
  tell $ show c ++ ":" ++ printType ltyp
printArg (CVar vn, ltyp) = do
  tell $ vn ++ ":" ++ printType ltyp

-- >>> printArg (Imm 5, U64)
-- WriterT (Identity ((),"5:u"))

printArgList :: (Show a) => LArgList a -> ProgWriter
printArgList [] = return ()
printArgList (arg : ls) = do
  printArg arg
  tell " "
  printArgList ls

-- >>> printArgList ([(Imm 0, U64), (CVar "x", U64) ])
-- WriterT (Identity ((),"0:i64 x:i64 "))

printInstr :: (Show a) => LInstr a -> ProgWriter
printInstr (Instr {op = op, args_read = ar, args_consumed = ac, args_produced = ap}) =
  do
    printArgList ac
    printArr
    printOp op
    printArgList ar
    printArr
    printArgList ap
  where
    printOp (PD pd) = tell $ printf "%s " (showPredef pd)
    printOp (Call fn) = tell $ printf "%s " fn
    printOp (UnCall fn) = tell $ printf "%s " fn

-- >>> printInstr $ Instr {op = PD Plus, args_read = [(CVar "a", U64)], args_consumed = [(CVar "b", U64)], args_produced = [(CVar "c", U64)]}
-- WriterT (Identity ((),"b:u |> + a:u |> c:u \n"))

printBlock :: (Show a) => LBlock a -> ProgWriter
printBlock b =
  do
    printEntry
    printInstrs $ instructions b
    printExit
  where
    printEntry :: ProgWriter
    printEntry =
      do
        let (inlabels, args) = entry b
        printLabs inlabels
        printArr
        printArgList args
        tell "\n"
    printLabs :: [Label] -> ProgWriter
    printLabs (l : ls) = tell (l ++ " ") >> printLabs ls
    printLabs [] = return ()

    printInstrs [] = return ()
    printInstrs (ins : instrs) = printInstr ins >> tell "\n" >> printInstrs instrs
    printExit = do
      let (outlabs, args) = exit b
      printArgList args
      printArr
      printLabs outlabs
      tell "\n"

printFunc :: (Show a) => LFunc a -> ProgWriter
printFunc (fname, args, blocks) = do
  tell $ printf "function %s " fname
  printArgList args
  tell "\n\n"
  printBlocks blocks
  where
    printBlocks [] = return ()
    printBlocks (b : bs) = printBlock b >> tell "\n" >> printBlocks bs

printProg :: (Show a) => LProgram a -> String
printProg = pprint

printProg_ :: Show a => LProgram a -> ProgWriter
printProg_ prog = do
  mapM_ printFunc prog

class Printable a where
  pFun :: a -> ProgWriter
  pFun = tell . pprint
  pprint :: a -> String
  pprint a = let (_, printed) = runWriter (pFun a) in printed


instance (Show a) => Printable (LInstr a) where
  pFun = printInstr

instance (Show a) => Printable (LProgram a) where
  pFun = printProg_

instance (Show a) => Printable (LBlock a) where
  pFun = printBlock

instance (Show a) => Printable (LArgList a) where
  pFun = printArgList

instance (Show a) => Printable (LVal a) where
  pprint = show

instance (Show a) => Printable (LFunc a) where
  pFun = printFunc

instance Printable LType where
  pFun = mPrintType

instance Printable FunType where
  pFun FType { fargs_read = fr, fargs_consumed = fc, fargs_produced = fp} = do
    plist fr
    tell " -> "
    plist fc
    tell " <=> "
    plist fp
   where
     plist [] = tell "Ø"
     plist [t] = mPrintType t
     plist (t:ts) = mPrintType t >> tell ", " >> plist ts

instance Printable a => Printable (Store a) where
  pFun vt = tell "[" >> pFun_ vt >> tell "]"
    where
      pFun_ :: Printable a => Store a -> ProgWriter
      pFun_ [] = tell ""
      pFun_ [(vn, val)] = tell (printf "%s -> " vn) >> pFun val
      pFun_ ((vn, val) : vt) = do
        tell $ printf "%s -> " vn
        pFun val >> tell ", "
        pFun_ vt


-- Print a list of pprintable
pprintList :: Printable a => [a] -> String
pprintList [] = "[]"
pprintList a =
  let elements = map pprint a
  in printf "[%s]" $ coll elements
 where
  coll :: [String] -> String
  coll [] = ""
  coll [s] = s
  coll (s: ss) = s ++ ", " ++ coll ss
