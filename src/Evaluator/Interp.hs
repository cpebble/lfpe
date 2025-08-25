module Evaluator.Interp where

import Evaluator.Defs
import Evaluator.Helpers
import Evaluator.EM
import AST
import Util
import Data.Bits hiding (And, Xor)
import Data.Functor ((<&>))
import Text.Printf (printf)
import Data.List (elemIndex)
import Predefs
import Printer
import Control.Monad (when)
import Invert
-- Evaluator functions
evalInstr :: LInstr ProgType -> Evaluator ()
evalInstr instr = do
  modify (\s -> s {curInstruction = Just instr})
  -- Get list of parameters
  readVals <- mapM getTVal $ args_read instr
  consumedVals <- mapM getTVal $ args_consumed instr
  -- Unbind all vars which get consumed
  let consumedVars = getVNames $ args_consumed instr
  mapM_ vunbind consumedVars
  -- Evaluate
  vals_produced <- evalOp (op instr) readVals consumedVals
  -- Check or Bind results
  let producedVals = args_produced instr
  bindResults producedVals vals_produced

evalOp :: LOp -> [ProgType] -> [ProgType] -> Evaluator [ProgType]
evalOp (PD predef) = evalPredef predef
evalOp (Call fname) = \rvals cvals ->
  do
    fun <- flookup fname
    evalFun fun rvals cvals
evalOp (UnCall fname) = \rvals cvals ->
  do
    fun <- iflookup fname
    evalFun fun rvals cvals


evalPredef :: Predef -> [ProgType] -> [ProgType] -> Evaluator [ProgType]
evalPredef Plus [a] [b] = return [a + b]
evalPredef Minus [a] [b] = return [b - a]
evalPredef RotateL [] [a] = return [rotateL a 1]
evalPredef RotateR [] [a] = return [rotateR a 1]
evalPredef Xor [a] [b] = return [a `xor` b]
evalPredef And [a, b] [p] = return [p `xor` (a .&. b)]
evalPredef Not [] [a] = return [complement a]
evalPredef Lt [a, b] [p] = return [p `xor` boolToInt (a < b)]
evalPredef Eq [a, b] [p] = return [p `xor` boolToInt (a == b)]
evalPredef MSwap [p, i] [a] = do
  b <- memread p i
  memwrite p i a
  return [b]
evalPredef Alloc [] [n] = alloc n <&> (: [])
evalPredef Free [] [p] = free p <&> (: [])
evalPredef predef rvals cvals = rterr $ printf "Predef type mismatch. PD: %s, Read: %s, Consumed: %s. PDType is %s" (showPredef predef) (show rvals) (show cvals) (pprint $ predefType predef)

-- evaluate a block, then jump
evalBlock :: LBlock ProgType -> Label -> [ProgType] -> Evaluator [ProgType]
evalBlock block label params = do
  -- Bind entry parameters
  let (labels, inselect : bargs) = entry block
  -- Handle inselect
  case inselect of
    (Imm _, _) -> return ()
    (CVar vn, _) ->
      case elemIndex label labels of
        Nothing -> inerr $ printf "Cannot get entry label %s of [%s]" label (unwords labels)
        Just i -> vbind vn i
  -- Update source block
  modify $ \s -> s {curBlock = labels}
  bindResults bargs params
  -- Evaluate all instructions
  mapM_ evalInstr (instructions block)
  modify $ \s -> s {curInstruction = Nothing}
  -- Select label, gather params and jump
  let (labels, outselect : bargs) = exit block
  lselect <- getTVal outselect
  label <- selectLabel labels lselect
  params <- mapM getTVal bargs
  -- Jump
  case label of
    "End" -> return params
    "Abyss" -> rterr "Tried to jump into the Abyss"
    lab -> do
      block <- eGetBlock lab
      evalBlock block lab params
  where
    selectLabel :: [Label] -> ProgType -> Evaluator Label
    selectLabel labels ind =
      if ind >= length labels
        then rterr $ printf "Invalid Jump index %d labels %s" ind (show labels)
        else return $ labels !! ind

-- Entrypoint for calling or evaluating
evalFun :: LFunc ProgType -> [ProgType] -> [ProgType] -> Evaluator [ProgType]
evalFun f@(fname, fargs, blocks) readparams consumedparams =
  do
    pushStackFrame
    -- Save function in state(mostly for debugging)
    modify (\s -> s {function = f})
    -- Get beginblock and types
    begBlock <- eGetBlock "Begin"
    let (_ : btyps) = getBlockTypes begBlock
    when (length consumedparams /= length btyps) $ rterr "Consumed Parameter mismatch in call"
    -- Bind read params
    mapM_
      ( \(val, (par, _)) ->
          case par of
            CVar vn -> vbind vn val
            -- This is a weird case where a function defines an immediate as a parameter
            -- I don't see any reason to do this, but it is not disallowed
            Imm val_ ->
              if val == val_
                then return ()
                else rterr $ printf "Function %s has static parameter %s but called with %s" fname (show par) (show val)
      )
      $ zip readparams fargs

    -- Start block evaluation
    results <- evalBlock begBlock "Begin" consumedparams
    -- Exit frame then return
    popStackFrame
    return results

-- Load a program into Context
loadProg :: LProgram ProgType -> Evaluator ()
loadProg [] = return ()
loadProg (f : fs) = do
  let (fname, _, _) = f
  ftab <- getStateComp ftable
  case mlookup ftab fname of
    Left _ -> return ()
    Right _ -> iperr $ printf "Tried to load function %s which is already loaded" fname
  ifbind fname $ invert f
  fbind fname f
  loadProg fs

callByName fname rp cp = do
  f <- flookup fname
  evalFun f rp cp

