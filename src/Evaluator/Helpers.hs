module Evaluator.Helpers where

import Evaluator.EM
import Evaluator.Defs
import AST
import Util
import Text.Printf (printf)
import Printer (pprint)
import Data.List (partition)
import Control.Monad (when)

vbind k v = modify (\s -> s {vtable = mbind (vtable s) k v})

vunbind k = modify (\s -> s {vtable = munbind (vtable s) k})

fbind k v = modify (\s -> s {ftable = mbind (ftable s) k v})

funbind k = modify (\s -> s {ftable = munbind (ftable s) k})

ifbind k v = modify (\s -> s {iftable = mbind (iftable s) k v})

ifunbind k = modify (\s -> s {iftable = munbind (iftable s) k})


-- Lookup in stores
wrapUtil :: Either String a -> Either InterpException a
wrapUtil (Left err) = Left (RuntimeError err)
wrapUtil (Right a) = Right a
mWrapUtil :: Either String a -> Evaluator a
mWrapUtil val = Eval $ \s -> (wrapUtil val, s)
elookup f k = Eval $ \s ->
  let tab = f s
   in (wrapUtil $ mlookup tab k, s)

vlookup = elookup vtable

flookup = elookup ftable

iflookup = elookup iftable


curFunName :: Evaluator Label
curFunName = getState >>= \s -> let (n, _, _) = function s in return n

blocks :: Evaluator [LBlock ProgType]
blocks = getState >>= \s -> let (_, _, blocks) = function s in return blocks


-- lift getblock in Evaluator
eGetBlock :: Label -> Evaluator (LBlock ProgType)
eGetBlock bn = do
  bs <- blocks
  case getBlock bs bn of
    Left err -> rterr err
    Right bl -> return bl


-- Get block types
getBlockTypes :: LBlock ProgType -> [LType]
getBlockTypes = map snd . snd . entry


-- Unpack a variable
getVal (Imm v) = return v
getVal (CVar vn) = vlookup vn

-- Unpack a typed variable
getTVal (Imm v, _) = return v
getTVal (CVar vn, _) = vlookup vn

-- Utility to bind a list of results
bindResults :: LArgList ProgType -> [ProgType] -> Evaluator ()
bindResults args vals =
  if length args /= length vals
    then rterr $ printf "Length Mismatch between vars %s and params %s" (pprint args) (show vals)
    else bindResults_ args vals
 where
    bindResults_ ((Imm a, _) : args) (val : vals) =
      if a == val
        then bindResults args vals
        else rterr $ printf "Got %d should be %d" val a
    -- Need to bind variable
    bindResults_ ((CVar a, _) : args) (val : vals) =
      vbind a val >> bindResults args vals
    bindResults_ (_ : _) [] = rterr "Not enough values for bind"
    bindResults_ [] (_ : _) = rterr "Not enough arguments for bind"
    bindResults_ [] [] = return ()

-- Memory functions
alloc :: Int -> Evaluator ProgType
alloc n = Eval $ \s@(ES {memory = mem}) ->
  let newpointer = case mem of
        [] -> 0
        ((pointer, _) : _) -> pointer + 1
      newblock = MemBlock {block = replicate n 0, size = n}
   in (Right newpointer, s {memory = (newpointer, newblock) : mem})

free :: Int -> Evaluator ProgType
free p = do
  mem <- getStateComp memory
  -- Use of partition simplifies this function body quite a bit
  let (b_, newMem) = partition (\(i, _) -> i == p) mem
  b <- case b_ of
    [] -> inerr $ printf "Block with pointer %d not found" p
    [(_, b)] -> return b
    (_ : _) -> iperr "Multiple blocks allocated with the same pointer"
  verifyBlock b
  modify (\s -> s {memory = newMem})
  return $ size b
  where
    verifyBlock :: MemBlock -> Evaluator ()
    verifyBlock MemBlock {block = b} =
      mapM_ (\el -> when (el /= 0) $ rterr "Tried to free nonEmpty block") b

memread :: ProgType -> Int -> Evaluator ProgType
memread p i = do
  m <- getStateComp memory
  b <- case lookup p m of
    Nothing -> inerr $ printf "invalid pointer %d" p
    Just b -> return b
  when (i >= size b) $ inerr $ printf "Index out of bounds[%d] %d" (size b) i
  return $ block b !! i

-- Note this is expensive because of the use of list
memwrite :: ProgType -> Int -> Int -> Evaluator ()
memwrite p i src = do
  m <- getStateComp memory
  b <- case lookup p m of
    Nothing -> inerr $ printf "invalid pointer %d" p
    Just b -> return b
  newMem <- mapM changeBlock m
  modify (\s -> s {memory = newMem})
  where
    replaceInList :: [Int] -> Int -> Int -> [Int]
    replaceInList ls i val =
      let head = take i ls
          tail = drop (i + 1) ls
       in head ++ (val : tail)
    changeBlock (p_, b)
      | p /= p_ = return (p_, b)
      | i >= size b = inerr $ printf "Index out of bounds[%d] %d" (size b) i
      | otherwise =
          let dat = block b
              dat_ = replaceInList dat i src
           in return (p, b {block = dat_})

memlength :: ProgType -> Evaluator Int
memlength p = do
    m <- getStateComp memory
    b <- case lookup p m of
      Nothing -> inerr $ printf "invalid pointer %d" p
      Just b -> return b
    return $ size b

-- Used when evaluating to int
boolToInt :: Bool -> ProgType
boolToInt True = 1
boolToInt False = 0
