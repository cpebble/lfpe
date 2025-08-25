{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use lambda-case" #-}
module PE.JumpElimination (runJumpElimination) where

import AST
import Control.Monad (when)
import Control.Monad.Except
import Control.Monad.State
import Data.Maybe (mapMaybe)
import Debug.Trace (trace)
import Printer
import Text.Printf (printf)
import qualified Util as U

type ProgType = Int

data ElimST = EST
  { blocks :: [LBlock ProgType],
    newBlocks :: [LBlock ProgType],
    jumpTargets :: [Label]
  }

type ElimEval = StateT ElimST (Except String)

getBlock :: Label -> ElimEval (LBlock ProgType)
getBlock lab = do
  bs <- gets blocks
  liftEither $ U.getBlock bs lab

addNewBlock :: LBlock ProgType -> ElimEval ()
addNewBlock b = do
  s <- get
  put $ s {newBlocks = b : (newBlocks s)}

initState :: [LBlock ProgType] -> ElimST
initState blocks =
  let jtargets = getJumpTargets blocks
      filteredBlocks = removeDeadLabels jtargets blocks
   in EST
        { blocks = filteredBlocks,
          jumpTargets = jtargets,
          newBlocks = []
        }

getJumpTargets :: [LBlock ProgType] -> [Label]
getJumpTargets = concatMap (\Block {exit = (labs, _)} -> labs)

removeDeadLabels :: [Label] -> [LBlock ProgType] -> [LBlock ProgType]
removeDeadLabels targets =
  map (removeDeadPrefix . filterAbyss . removeDeadLabelPostFix)
  -- map (filterAbyss)
  where
    removeDeadPrefix b@Block {entry = (labs, selector : args), instructions = instrs}
      | null (takeWhile (== "Abyss") labs) = b
      | length (dropWhile (== "Abyss") labs) == 1 =
          let n_dropped = length (takeWhile (== "Abyss") labs)
           in case selector of
                (Imm x, typ) ->
                  b
                    { entry = (dropWhile (== "Abyss") labs, (Imm $ x - n_dropped, typ) : args)
                    }
                (CVar vn, typ) ->
                  let newInstr =
                        Instr
                          { op = PD Plus,
                            args_read = [(Imm 0, U64)],
                            args_produced = [(CVar vn, typ)],
                            args_consumed = [(Imm n_dropped, U64)]
                          }
                   in b
                        { entry = (dropWhile (== "Abyss") labs, (Imm 0, U64) : args),
                          instructions = newInstr : instrs
                        }
      | otherwise =
          let n_dropped = length (takeWhile (== "Abyss") labs)
           in case selector of
                (Imm x, typ) ->
                  b
                    { entry = (dropWhile (== "Abyss") labs, (Imm $ x - n_dropped, typ) : args)
                    }
                -- In this case, we need to slot in a temporary variable.
                -- Outside of scope for this project :'(
                (CVar vn, typ) ->
                  let newVn = vn ++ "__shunted"
                      newInstr =
                        Instr
                          { op = PD Plus,
                            args_read = [(Imm n_dropped, U64)],
                            args_produced = [(CVar vn, typ)],
                            args_consumed = [(CVar newVn, typ)]
                          }
                   in b
                        { entry = (dropWhile (== "Abyss") labs, (CVar newVn, typ) : args),
                          instructions = newInstr : instrs
                        }

    filterAbyss b@Block {entry = (labs, args)} =
      b {entry = (map (\l -> if l `elem` targets then l else "Abyss") labs, args)}
    removeDeadLabelPostFix block@Block {entry = (labs, args)}
      | length labs == 1 = block
      | null labs = error (pprint block)
      | otherwise =
          let newLabs = reverse . dropWhile (`notElem` targets) . reverse $ labs
           in block {entry = (newLabs, args)}

x :: LBlock a
x = Block {instructions = [], exit = (["Entry"], []), entry = (["Weird", "Label", "Here", "Entry"], [(CVar "a", U64)])}

-- >>> removeDeadLabels ["Entry", "Here"] [x]
-- [Block {entry = (["Here","Entry"],[(CVar "a__shunted",U64)]), instructions = [Instr {op = PD Plus, args_read = [(Imm 2,U64)], args_consumed = [(CVar "a__shunted",U64)], args_produced = [(CVar "a",U64)]}], exit = (["Entry"],[])}]

rename src target = Instr {op = PD Plus, args_read = [(Imm 0, U64)], args_produced = [target], args_consumed = [src]}

worklist [] = return ()
worklist (b : bs) = do
  nbs <- gets newBlocks
  if b `elem` nbs
    then worklist bs
    else do
      let targets = fst $ exit b
      canI <- canInline targets
      if canI
        then inlineBlock b >>= \b_ -> worklist (b_ : bs)
        else
          (addNewBlock b) >> mapM getBlock (filter (/= "End") targets) >>= \newbs -> worklist (bs ++ newbs)
  where
    canInline :: [Label] -> ElimEval Bool
    canInline ["End"] = return False
    canInline [target] = do
      target <- getBlock target
      let targetlabs = fst . entry $ target
      let (selector : _) = snd . entry $ target
      let immSelect = case fst selector of
            Imm _ -> True
            CVar vn -> True
      return $ length targetlabs == 1 && immSelect
    canInline _ = return False
    hasProcessed :: Label -> ElimEval Bool
    hasProcessed label = do
      nbs <- gets newBlocks
      let newLabs = concat $ map (fst . entry) nbs
      return $ label `elem` newLabs

inlineBlock :: LBlock ProgType -> ElimEval (LBlock ProgType)
inlineBlock b@Block {instructions = instrs, exit = (targets, select : exitarguments)} = do
  tblock <- case targets of
    [tblock] -> getBlock tblock
    _ -> throwError "inlineBlock called on invalid block"

  let (tbargs) = snd . entry $ tblock
  -- Now map all the outgoing values to the ingoing values
  let renames = mapMaybe handleArgument $ zip ((Imm 0, U64) : exitarguments) tbargs
  -- combine renames and target block instructions
  let (ins : inss) = instrs ++ renames ++ instructions tblock
  let (exlabs, exargs) = exit tblock
  let consumed =
        varsConsumed (ins : inss)
          ++ mapMaybe
            ( \(pval, t) -> case pval of
                Imm _ -> Nothing
                CVar vn -> Just vn
            )
            (exargs)
  let (finalInstrs, replacements) = replaceVars consumed [] [] ins inss
  -- In case we need to rename an exit value
  let newExitVars =
        foldl
          ( \acc (orig, new) ->
              map
                ( \val ->
                    case val of
                      (Imm x, typ) -> (Imm x, typ)
                      (CVar vn, typ) -> if vn == orig then (CVar new, typ) else (CVar vn, typ)
                )
                acc
          )
          (exargs)
          replacements

  return
    Block
      { entry = entry b,
        instructions = finalInstrs,
        exit = (exlabs, newExitVars)
      }
  where
    handleArgument ((Imm _, _), (Imm _, _)) = Nothing
    handleArgument (outval, inval) = Just $ rename outval inval

-- | Replace all instances of varname 'src' with 'target'
replaceVar :: String -> String -> [LInstr a] -> [LInstr a]
replaceVar src target = map (replaceInst)
  where
    replaceInst instr@(Instr {op = op, args_read = ar, args_produced = ap, args_consumed = ac}) =
      let newar = map replaceVar_ ar
          newac = map replaceVar_ ac
          newap = map replaceVar_ ap
       in Instr {op = op, args_read = newar, args_produced = newap, args_consumed = newac}
    replaceVar_ (CVar vn, t)
      | vn == src = (CVar target, t)
      | otherwise = (CVar vn, t)
    replaceVar_ var = var

varsConsumed :: [LInstr ProgType] -> [String]
varsConsumed =
  concatMap
    ( mapMaybe
        ( \(pval, _) -> case pval of
            Imm _ -> Nothing
            CVar vn -> Just vn
        )
        . args_consumed
    )

removeNoops :: LBlock ProgType -> LBlock ProgType
removeNoops b = undefined
  where
    findNoop consumed cur@Instr {op = PD Plus, args_consumed = [(CVar srcvn, _)], args_produced = [(CVar targetvn, _)], args_read = [(Imm 0, _)]}
      -- In this case, we can safely replace the vars
      | targetvn `elem` consumed = Just (srcvn, targetvn)
      | otherwise = Nothing
    findNoop consumed instr = Nothing

replaceVars :: [String] -> [(String, String)] -> [LInstr ProgType] -> LInstr ProgType -> [LInstr ProgType] -> ([LInstr ProgType], [(String, String)])
replaceVars consumed replaced left cur@Instr {op = PD Plus, args_consumed = [(CVar srcvn, _)], args_produced = [(CVar targetvn, _)], args_read = [(Imm 0, _)]} (next : right)
  -- In this case, we can safely replace the vars
  | targetvn `elem` consumed =
      let (newNext : newRight) = replaceVar targetvn srcvn (next : right)
       in replaceVars consumed ((targetvn, srcvn) : replaced) left newNext newRight
  | otherwise = replaceVars consumed replaced (left ++ [cur]) next right
replaceVars consumed replaced left cur (next : right) = replaceVars consumed replaced (left ++ [cur]) next right
replaceVars consumed replaced left cur [] = (left ++ [cur], replaced)

runJumpElimination :: [LBlock ProgType] -> Either String [LBlock ProgType]
runJumpElimination blocks = do
  let init = initState blocks
  bblock <- U.getBegin blocks
  st <- runExcept $ execStateT (worklist [bblock]) init
  return . reverse $ newBlocks st
