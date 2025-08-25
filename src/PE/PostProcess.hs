module PE.PostProcess (cleanupNames) where

import AST
import Control.Monad.State
import Data.List (elemIndex)
import Util

-- Constants defining output
dontAnnotateFirst = True

type ProgType = Int

data LabState = LS
  { lstore :: Store String,
    lcounts :: Store Int
  }

type LabST = State LabState

emptyState =
  LS
    { lstore = [("Begin", "Begin"), ("End", "End"), ("Abyss", "Abyss")],
      lcounts = []
    }

origLabel [] = error "Not in correct format"
origLabel "Begin" = "Begin"
origLabel "End" = "End"
origLabel ('_' : lab_) = origLabel lab_
origLabel lab_ = origLabel_ lab_
  where
    origLabel_ [] = ""
    origLabel_ ('_' : '_' : vns) = ""
    origLabel_ (c : vns) = c : origLabel_ vns

origVN [] = ""
origVN ('_' : '_' : vns) = ""
origVN (c : vns) = c : origVN vns

getNext :: Label -> LabST Int
getNext lab = do
  st <- get
  let lcs = lcounts st
  case mlookup lcs lab of
    Left _ -> (put $ st {lcounts = mbind lcs lab 1}) >> return 0
    Right i -> (put $ st {lcounts = mbind lcs lab (i + 1)}) >> return i

bindLabel :: Label -> Label -> LabST ()
bindLabel orig new = do
  st <- get
  let ltab = lstore st
  put $ st {lstore = mbind ltab orig new}

getOrMakeCleanLabel lab = do
  lst <- gets lstore
  case mlookup lst lab of
    Right l -> return l
    Left _ -> do
      let baselab = origLabel lab
      i <- getNext baselab
      let newlab = if i == 0 && dontAnnotateFirst
                    then baselab
                    else baselab ++ ('_' : show i)
      bindLabel lab newlab
      return newlab

getOrMakeCleanVN vn = do
  lst <- gets lstore
  case mlookup lst vn of
    Right l -> return l
    Left _ -> do
      let basevn = origVN vn
      i <- getNext basevn
      let newlab = if i == 0 && dontAnnotateFirst
                    then basevn
                    else basevn ++ ('_' : show i)
      bindLabel vn newlab
      return newlab

cleanArgList :: LArgList a -> LabST (LArgList a)
cleanArgList = mapM cleanArg

cleanArg (Imm v, t) = return (Imm v, t)
cleanArg (CVar v, t) = getOrMakeCleanVN v >>= \vn_ -> return (CVar vn_, t)

cleanInstr Instr {op = op, args_read = ar, args_produced = ap, args_consumed = ac} = do
  ac_ <- cleanArgList ac
  ar_ <- cleanArgList ar
  ap_ <- cleanArgList ap
  return Instr {op = op, args_read = ar_, args_produced = ap_, args_consumed = ac_}

cleanUpBlock :: LBlock a -> LabST (LBlock a)
cleanUpBlock b@Block {exit = (exlabs, exargs), entry = (inlabs, inargs)} = do
  newEntryLabels <- mapM getOrMakeCleanLabel inlabs
  newInArgs <- cleanArgList inargs
  newInstrs <- mapM cleanInstr $ instructions b
  newExitLabels <- mapM getOrMakeCleanLabel exlabs
  newExArgs <- cleanArgList exargs
  return
    b
      { entry = (newEntryLabels, newInArgs),
        instructions = newInstrs,
        exit = (newExitLabels, newExArgs)
      }

cleanupNames :: LFunc a -> LFunc a
cleanupNames f@(fn, far, fblocks) =
  let newBlocks = evalState (mapM cleanUpBlock fblocks) emptyState
   in (fn, far, newBlocks)

-- I need something for the case where only one label is a jump target
getJumpTargets :: LFunc ProgType -> [Label]
getJumpTargets (_, _, blocks) =
  concatMap (\Block {exit = (labs, _)} -> labs) blocks

cleanupJumps :: LFunc ProgType -> LFunc ProgType
cleanupJumps f@(_, _, blocks) =
  let jtargets = getJumpTargets f
      cleanedblocks = undefined
   in undefined
  where
    removeFirstBadJump jtargets b@Block {entry = (inlabs, selector : inargs)} =
      case dropWhile (`elem` jtargets) inlabs of
        -- If no bad jumps then return
        [] -> b
        toRemove : _ ->
          undefined

removeLabel :: Label -> LBlock ProgType -> LBlock ProgType
removeLabel lab b@Block {entry = (inlabs, (Imm i, t) : inargs)} =
  case elemIndex lab inlabs of
    Nothing -> b -- I guess it's already removed
    Just j ->
      let newI
            | j == i = error "Can't remove entry target"
            | j < i = i - 1
            | otherwise = i
          newLabs = filter (/= lab) inlabs
          newInArgs = (Imm newI, t) : inargs
       in b {entry = (newLabs, newInArgs)}
-- Interesting case where we need to still produce the variable
removeLabel lab b@Block {entry = (inlabs, (CVar vn, t) : inargs)} =
  case elemIndex lab inlabs of
    Nothing -> b -- I guess it's already removed
    Just j ->
      let newLabs = filter (/= lab) inlabs
          newInArgs = (Imm j, t) : inargs
       in b {entry = (newLabs, newInArgs)}

testB :: LBlock ProgType
testB =
  Block
    { exit = ([], []),
      instructions = [],
      entry =
        ( [ "Lab1",
            "Lab2",
            "Lab3",
            "Lab4",
            "Lab5"
          ],
          [(Imm 2, U64), (CVar "i", U64)]
        )
    }

-- >>> removeLabel "Lab1" testB
-- Block {entry = (["Lab2","Lab3","Lab4","Lab5"],[(Imm 1,U64),(CVar "i",U64)]), instructions = [], exit = ([],[])}

-- >>> removeLabel "Lab4" testB
-- Block {entry = (["Lab1","Lab2","Lab3","Lab5"],[(Imm 2,U64),(CVar "i",U64)]), instructions = [], exit = ([],[])}
--
--
