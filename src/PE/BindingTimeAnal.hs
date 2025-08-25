module PE.BindingTimeAnal
  ( runBTEval,
    findDivision,
    findDivisionSinglePass,
    BType (S, D),
    BTStore,
  )
where

import AST
import Control.Monad (when)
import Control.Monad.State
import Data.Functor ((<&>))
import Data.Maybe (isJust, isNothing)
import Debug.Trace (trace)
import Invert
import Printer
import Text.Printf
import Util

data BType = S | D
  deriving (Show, Read, Eq)

instance Printable BType where
  pprint = show

type BTEval = State BTStore

type BTStore = Store BType

-- Is a value static?
static :: LVal a -> BTEval Bool
static (Imm _) = return True
static (CVar vn) =
  get >>= \bt -> case mlookup bt vn of
    Left _ -> tbind vn S >> return True
    Right S -> return True
    Right D -> return False

-- Is a list of values static?
statics :: [LVal a] -> BTEval Bool
statics [] = return True
statics (val : vals) =
  static val >>= \isS ->
    if isS
      then statics vals
      else return False

-- Incomplete
-- Type of a Value
typeOf :: LVal a -> BTEval BType
typeOf a = static a >>= \isS -> return $ if isS then S else D

--
-- Modified so we never flip a dynamic to a static
tbind :: String -> BType -> BTEval ()
tbind vn S = modify $ \bt -> case mlookup bt vn of
  Left _ -> mbind bt vn S
  Right S -> bt
  Right D -> bt
tbind vn D = modify $ \bt -> mbind bt vn D

-- Evaluate an instruction and change bindings
btevalInstr :: (Show a) => LInstr a -> BTEval ()
-- Special case for memory instructions
btevalInstr instr@Instr {args_read = ar, args_consumed = ac, args_produced = ap} =
  do
    statread <- statics $ map fst ar
    statcons <- statics $ map fst ac
    let prodT = if statread && statcons then S else D
    -- If there is anything dynamic, let pointer be dynamic
    -- when (prodT == D && op instr == PD MSwap) memoryInvolved
    mapM_
      ( \val -> case fst val of
          Imm _ -> return ()
          CVar vn -> tbind vn prodT
      )
      ap
  where
    memoryInvolved = do
      case ar of
        [pointer, _] -> case fst pointer of
          -- Pointers shouldn't be immediates, but we might construct some test cases anyways
          Imm _ -> return ()
          CVar vn -> tbind vn D
        _ -> error $ printf "Malformed instruction:\n%s\nPointer isn't expected type" (pprint instr)

btevalBlock :: (Show a) => LBlock a -> BTEval [BType]
btevalBlock Block {entry = entr, instructions = instrs, exit = (exlabs, _ : exparms)} = do
  handleEntry entr
  mapM_ btevalInstr instrs
  mapM (typeOf . fst) exparms
  where
    handleEntry (labs, selector : enparms) =
      do
        when
          (length labs == 1)
          ( case fst selector of
              Imm _ -> return ()
              CVar vn -> tbind vn S
          )
        mapM_
          (typeOf . fst)
          (selector : enparms)

btevalFun :: (Show a) => LFunc a -> BTEval BTStore
btevalFun f@(fname, parms, blocks) =
  do
    handleBlocks [] ["Begin"]
    get
  where
    tgetBlock :: [LBlock a] -> String -> (Maybe (LBlock a))
    tgetBlock bls lab =
      case getBlock bls lab of
        Left err -> Nothing --
        Right b -> Just b
    handleBlocks :: [String] -> [String] -> BTEval ()
    handleBlocks _ [] = return ()
    handleBlocks visited (cur : tail) =
      if cur `elem` visited || cur == "End"
        then handleBlocks visited tail
        else do
          let bMaybe = tgetBlock blocks cur
          let b = case bMaybe of
                Just b -> b
                Nothing -> error (printf "Block %s not found in %s. Was Typecheck forgotten?\nBlocks: %s" cur fname (concatMap (show . fst . entry) blocks))
          out <- btevalBlock b
          let (exlabs, exargs) = exit b
          -- bind exit arguments
          mapM_ -- Map over every exit label
            ( \jmptarget ->
                when (jmptarget /= "End") $ do
                  case tgetBlock blocks jmptarget of
                    Nothing -> return ()
                    Just b_ -> do
                      let (_, _ : b_args) = entry b_
                      mapM_ -- Map the calculated jump parameters to known block types
                        ( \(jmptyp, (val, _)) ->
                            case val of
                              Imm _ -> return ()
                              CVar vn -> tbind vn jmptyp
                        )
                        $ zip out b_args
            )
            exlabs
          -- Add real exit labels to worklist
          -- We filter this because some jumps might be invalid during
          -- specialization
          let realExLabs = filter (isJust . tgetBlock blocks) exlabs
          handleBlocks (cur : visited) $ tail ++ realExLabs

runBTEval :: BTEval a -> BTStore -> BTStore
runBTEval = execState

findDivisionSinglePass :: (Show a) => LFunc a -> BTStore -> BTStore
findDivisionSinglePass f st =
  runBTEval (fixpoint f) st
  where
    fixpoint f =
      do
        s1 <- get
        s2 <- btevalFun f
        if s1 == s2
          then return s1
          else fixpoint f

findDivision :: (Show a) => LFunc a -> BTStore -> BTStore
findDivision f st =
  let divFront = runBTEval (fixpoint f) st
   in runBTEval (fixpoint $ invert f) divFront
  where
    fixpoint f =
      do
        s1 <- get
        s2 <- btevalFun f
        if s1 == s2
          then return s1
          else fixpoint f
