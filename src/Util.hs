{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Eta reduce" #-}
module Util where

import AST
import Control.Monad.Except (MonadError, throwError)
import Data.Maybe (mapMaybe)
import Text.Printf

getBlock :: [LBlock a] -> Label -> Either String (LBlock a)
getBlock [] lab = Left $ printf "No block '%s' available" lab
getBlock (block@(Block {entry = entr}) : bs) lab
  | lab `elem` fst entr = Right block
  | otherwise = getBlock bs lab

getBegin :: [LBlock a] -> Either String (LBlock a)
getBegin bs = getBlock bs "Begin"

-- Later, this could just be something like `getBegin . invert $ blocks`
getEnd :: [LBlock a] -> Either String (LBlock a)
getEnd [] = Left "No End block available"
getEnd (block@(Block {exit = exit}) : bs)
  | "End" `elem` fst exit = Right block
  | otherwise = getEnd bs

getAllLabs :: [LBlock a] -> Label -> Either String [Label]
getAllLabs bs lab =
  getBlock bs lab >>= return . fst . entry

blockLabels :: [LBlock a] -> [Label]
blockLabels = foldl (\acc b -> acc ++ (fst . entry) b) []

funLabels :: LFunc a -> [Label]
funLabels (_, _, bls) = blockLabels bls

transformBlocks :: (a -> b) -> [LBlock a] -> [LBlock b]
transformBlocks f blocks =
  map transformBlock blocks
  where
    transformBlock block =
      let (inlab, inargs) = entry block
          instrs = instructions block
          (outlab, outargs) = exit block
       in Block
            { entry = (inlab, transformArglist inargs),
              instructions = map transformInstruction instrs,
              exit = (outlab, transformArglist outargs)
            }
    transformArglist argv =
      map
        ( \(val, typ) ->
            case val of
              Imm a -> (Imm (f a), typ)
              CVar s -> (CVar s, typ)
        )
        argv
    transformInstruction instr =
      Instr
        { op = op instr,
          args_read = transformArglist $ args_read instr,
          args_consumed = transformArglist $ args_consumed instr,
          args_produced = transformArglist $ args_produced instr
        }

getVNames :: LArgList a -> [String]
getVNames =
  foldl
    ( \acc el -> case el of
        Imm a -> acc
        CVar vn -> vn : acc
    )
    []
    . map fst

repeated :: [String] -> Either String ()
repeated [_] = Right ()
repeated [] = Right ()
repeated (a : as)
  | a `elem` as = Left $ printf "Arg '%s' repeats" a
  | otherwise = repeated as

-- A Store which fits our 'Either' usage
type Store a = [(String, a)]

mbind :: Store a -> String -> a -> Store a
mbind st key val = case mlookup st key of
  Left _ -> (key, val) : st
  Right _ -> mbind (munbind st key) key val

munbind :: Store a -> String -> Store a
munbind ((k, v) : st) k_
  | k == k_ = st
  | otherwise = (k, v) : munbind st k_
munbind [] k_ = []

mlookup :: Store a -> String -> Either String a
mlookup [] k_ = Left $ "Unbound lookup " ++ k_
mlookup ((k, v) : st) k_
  | k == k_ = Right v
  | otherwise = mlookup st k_

handleEither :: (MonadError e m) => (t -> e) -> Either t a -> m a
handleEither errtyp f =
  case f of
    Left err -> throwError $ errtyp err
    Right a -> return a

-- A function definition is of the form function 𝑓 𝑎𝑠 𝑏𝑠 and specifies a function 𝑓
-- of type 𝑠 → 𝑡 ⇀↽ 𝑢. 𝑎𝑠 specifies the names and types of the read-only variables
-- used in 𝑓. 𝑏𝑠 is the blocks defining 𝑓. 𝑡 is the type of the arguments to the Begin label in
-- 𝑏𝑠, and 𝑢 is the type of the arguments to the End label in 𝑏𝑠.
funType :: LFunc a -> Either String FunType
funType f@(l, rargs, bs) = do
  bBlock <- getBegin bs
  eBlock <- getEnd bs
  Right
    FType
      { fargs_read = map snd rargs,
        fargs_consumed = tail . map snd . snd . entry $ bBlock,
        fargs_produced = tail . map snd . snd . exit $ eBlock
      }

instrType :: LInstr a -> FunType
instrType Instr {args_read = ar, args_produced = ap, args_consumed = ac} =
  ( FType
      { fargs_read = map snd ar,
        fargs_produced = map snd ap,
        fargs_consumed = map snd ac
      }
  )

functionConsumedVals :: LFunc a -> Either String [(LVal a, LType)]
functionConsumedVals (_, _, blocks) = do
  bblock <- getBegin blocks
  let (_ : args) = snd . entry $ bblock
  return args

functionProducedVals :: LFunc a -> Either String [(LVal a, LType)]
functionProducedVals (_, _, blocks) = do
  bblock <- getEnd blocks
  let (_ : args) = snd . exit $ bblock
  return args

functionROVals :: LFunc a -> [(LVal a, LType)]
functionROVals (_, fargs, _) = do
  fargs

getVNs :: [LVal a] -> [String]
getVNs =
  mapMaybe
    ( \lval -> case lval of
        Imm _ -> Nothing
        CVar vn -> Just vn
    )

getTypedVNs :: [(LVal a, b)] -> [String]
getTypedVNs = getVNs . map fst

isImmediate :: (LVal a, LType) -> Bool
isImmediate (Imm val, vtyp) = True
isImmediate (CVar vn, vtyp) = False

fBlocks :: LFunc a -> [LBlock a]
fBlocks (_, _, blocks) = blocks

fibpair =
  "function Fib2\n\
  \\n\
  \Begin |> 0:0 n:u\n\
  \0:0 0:u 1:u n:u |> Fib2 \n\
  \\n\
  \Fib2 L1 |> c:b x:u y:u m:u\n\
  \c:b |> = 0:u x:u |> c1:b\n\
  \0:b |> < 0:u m:u |> c1:b\n\
  \c1:b x:u y:u m:u |> L3 L2\n\
  \\n\
  \L2 |> 0:0 x1:u y1:u m1:u\n\
  \m1:u |> - 1:u |> m2:u\n\
  \x1:u |> + y1:u |> y2:u\n\
  \0:0 y1:u y2:u m2:u |> L1\n\
  \\n\
  \L3 |> 0:0 a:u b:u 0:u\n\
  \0:0 a:u b:u |> End\n\
  \"

-- Should be eqvlent to parseL4 fibpair. Included for visibility
parsedFibpair :: LProgram Int
parsedFibpair =
  [ ( "Fib2",
      [],
      [ Block {entry = (["Begin"], [(Imm 0, Null), (CVar "n", U64)]), instructions = [], exit = (["Fib2"], [(Imm 0, Null), (Imm 0, U64), (Imm 1, U64), (CVar "n", U64)])},
        Block
          { entry = (["Fib2", "L1"], [(CVar "c", Bool), (CVar "x", U64), (CVar "y", U64), (CVar "m", U64)]),
            instructions =
              [ Instr
                  { op = PD Eq,
                    args_read =
                      [ (Imm 0, U64),
                        (CVar "x", U64)
                      ],
                    args_consumed = [(CVar "c", Bool)],
                    args_produced = [(Imm 1, Bool)]
                  },
                Instr
                  { op = PD Lt,
                    args_read = [(Imm 0, U64), (CVar "m", U64)],
                    args_consumed = [(Imm 0, Bool)],
                    args_produced = [(CVar "c1", Bool)]
                  }
              ],
            exit = (["L3", "L2"], [(CVar "c1", Bool), (CVar "x", U64), (CVar "y", U64), (CVar "m", U64)])
          },
        Block
          { entry = (["L2"], [(Imm 0, Null), (CVar "x1", U64), (CVar "y1", U64), (CVar "m1", U64)]),
            instructions =
              [ Instr {op = PD Minus, args_read = [(Imm 1, U64)], args_consumed = [(CVar "m1", U64)], args_produced = [(CVar "m2", U64)]},
                Instr {op = PD Plus, args_read = [(CVar "y1", U64)], args_consumed = [(CVar "x1", U64)], args_produced = [(CVar "y2", U64)]}
              ],
            exit = (["L1"], [(Imm 0, Null), (CVar "y1", U64), (CVar "y2", U64), (CVar "m2", U64)])
          },
        Block
          { entry = (["L3"], [(Imm 0, Null), (CVar "a", U64), (CVar "b", U64), (Imm 0, U64)]),
            instructions = [],
            exit = (["End"], [(Imm 0, Null), (CVar "a", U64), (CVar "b", U64)])
          }
      ]
    )
  ]

-- >>> let ((_,_,x):_) = parsedFibpair in getBegin x
-- Right (Block {entry = (["Begin"],[(Imm 0,Null),(CVar "n",U64)]), instructions = [], exit = (["Fib2"],[(Imm 0,Null),(Imm 0,U64),(Imm 1,U64),(CVar "n",U64)])})

-- >>> let ((_,_,x):_) = parsedFibpair in getEnd x
-- Right (Block {entry = (["L3"],[(Imm 0,Null),(CVar "a",U64),(CVar "b",U64),(Imm 0,U64)]), instructions = [], exit = (["End"],[(Imm 0,Null),(CVar "a",U64),(CVar "b",U64)])})
