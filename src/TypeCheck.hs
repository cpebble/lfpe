-- module TypeCheck (typeCheck) where
module TypeCheck where

import AST
import Debug.Trace (trace)
import Parser
import Predefs (predefType)
import Printer (pprint)
import Text.Printf
import Util

-- | Allow for bool and uint to be compared
polymorphicBool = True

-- Type store
type TStore = Store LType -- [(String, LType)]

tbind :: TStore -> String -> LType -> TStore
tbind = mbind

tunbind :: TStore -> String -> Either String TStore
tunbind ts vn = tlookup ts vn >> Right (munbind ts vn)

tlookup :: TStore -> String -> Either String LType
tlookup = mlookup

-- Function store
type FStore = Store FunType

flookup :: FStore -> String -> Either String FunType
flookup = mlookup

-- List of parameter types and live variables
type BStore = Store ([LType], [String])

blookup :: BStore -> Label -> Either String ([LType], [String])
blookup = mlookup

typeCheck :: LProgram a -> Either String (LProgram a)
typeCheck p =
  do
    fs <- createFS p
    mapM (tcFun fs) p
  where
    createFS :: LProgram a -> Either String FStore
    createFS = mapM (\fun@(fname, _, _) -> funType fun >>= \ft -> Right (fname, ft))

createStore :: LArgList a -> Either String TStore
createStore args =
  do
    let st = createStore_ args
    checkDups st
    return st
  where
    createStore_ :: LArgList a -> TStore
    createStore_ [] = []
    createStore_ ((Imm _, _) : args) = createStore_ args
    createStore_ ((CVar s, typ) : args) = (s, typ) : createStore_ args
    checkDups :: TStore -> Either String ()
    checkDups = repeated . map fst

data TCArgs = TCArgs
  { fname :: String,
    vars_created :: [String],
    vars_destroyed :: [String],
    ftable :: FStore,
    vtable :: TStore,
    btable :: BStore,
    blocks :: [LBlock ()],
    worklist :: [LBlock ()]
  }
  deriving (Show)

empty :: TCArgs
empty =
  TCArgs
    { fname = "",
      vars_created = [],
      vars_destroyed = [],
      ftable = [],
      vtable = [],
      blocks = [],
      worklist = [],
      btable = []
    }

initArgs :: FStore -> TStore -> [LBlock a] -> String -> TCArgs
initArgs ft vt blocks fname =
  empty
    { ftable = ft,
      vtable = vt,
      vars_created = map fst vt,
      blocks = transformBlocks (const ()) blocks, -- Ignore actual values
      worklist = [],
      fname = fname
    }

-- Live
liveVars :: TCArgs -> [String]
liveVars (TCArgs {vars_created = vc, vars_destroyed = vd}) =
  filter (\var -> var `notElem` vd) vc

-- Type Check function
tcFun :: FStore -> LFunc a -> Either String (LFunc a)
tcFun fs f@(fname, argv, blocks) =
  do
    inStore <- createStore argv
    let roargs = map fst inStore
    let tcargs = initArgs fs inStore blocks fname
    endargs <- tcBlocks tcargs
    let lv = liveVars endargs
    -- Check only RO args left
    mapM_ (\vn -> if vn `elem` roargs then Right () else Left $ printf "Warning: Unconsumed arg %s" vn) lv
    -- Check All RO args unconsumed
    mapM_ (\vn -> if vn `elem` lv then Right () else Left $ printf "Warning: RO arg %s has been consumed" vn) roargs

    return f

type TCType a = TCArgs -> a -> Either String TCArgs

-- Type check a list of blocks from a function
tcBlocks :: TCArgs -> Either String TCArgs
tcBlocks args =
  case getBegin (blocks args) of
    Left _ -> Left $ printf "Can't typecheck function without Begin: '%s'" (fname args)
    Right bBlock ->
      let (labs, inparms) = entry bBlock
          intyps = map snd inparms
          initBStore = map (\lab -> (lab, (intyps, liveVars args))) labs
          args_ = args {btable = initBStore, worklist = [bBlock]}
       in do
            tc_ args_ []
  where
    tc_ :: TCArgs -> [String] -> Either String TCArgs
    tc_ args@(TCArgs {worklist = []}) visited = Right args
    tc_ args@(TCArgs {worklist = (bl : _)}) visited = do
      let lab = (head . fst . entry $ bl)
      args <- tcentry args (entry bl)
      args <- tcinstrs args (instructions bl)
      args <- tcexit args (exit bl)
      tc_ (args {worklist = drop 1 $ worklist args}) (lab : visited)

    tcinstrs args [] = Right args
    tcinstrs args (inst : instrs) =
      do
        args_ <- tcinstr args inst
        tcinstrs args_ instrs

    tcentry :: TCType ([Label], LArgList ())
    tcentry args (inlabs, inargs) =
      case addBlockParams args inargs of
        Left s -> Left $ printf "Block '%s' failed entry check with message:\n%s" (unwords inlabs) s
        Right args -> Right args

    addBlockParams :: TCType (LArgList ())
    addBlockParams args [] = Right args
    addBlockParams args ((Imm _, _) : parms) = addBlockParams args parms
    addBlockParams args ((CVar vn, typ) : parms)
      | vn `elem` (liveVars args) = Left $ printf "Block defines parameter '%s' which is already live\n" vn
      | otherwise =
          let vt_ = tbind (vtable args) vn typ
              vc_ = (vn : vars_created args)
              args_ = args {vtable = vt_, vars_created = vc_}
           in addBlockParams args_ parms

    tcexit :: TCType ([Label], LArgList ())
    tcexit args ([], outparams) = Right args
    tcexit args (["End"], outparams) = do
      let (outvals, _ : outtypes) = unzip outparams
      -- Exit consumes vars
      let consumedvnames =
            foldl
              ( \acc el -> case el of
                  Imm a -> acc
                  CVar vn -> vn : acc
              )
              []
              outvals
      -- Update list of consumed vars
      Right args {vars_destroyed = vars_destroyed args ++ consumedvnames}
    tcexit args ((lab : labs), outparams) = do
      let (outvals, _ : outtypes) = unzip outparams
      -- Exit consumes vars
      let consumedvnames =
            foldl
              ( \acc el -> case el of
                  Imm a -> acc
                  CVar vn -> vn : acc
              )
              []
              outvals
      -- Update list of consumed vars
      let args_ = args {vars_destroyed = vars_destroyed args ++ consumedvnames}
      -- Ensure types are valid for jump
      tcjumpparams args lab outtypes
      let bt = btable args_
      case blookup bt lab of
        -- Case 1: Block hasn't been encountered yet
        -- Check proper param types, Then add to end of list
        Left _ -> do
          dstblock <- getBlock (blocks args_) lab
          -- Record for all labels in destination block
          let btable_ = foldl (\acc el -> (el, (outtypes, liveVars args_)) : acc) (btable args_) (fst . entry $ dstblock)
           in tcexit (args_ {btable = btable_, worklist = worklist args ++ [dstblock]}) (labs, outparams)
        -- Case 2: Block has been encountered
        Right (parms, freevars) ->
          if liveVars args_ == freevars
            then tcexit args_ (labs, outparams)
            else Left $ printf "Warning, free variable mismatch in jump to %s. Expected: [%s] but got: [%s]" lab (unwords freevars) (unwords $ liveVars args_)
    tcjumpparams args lab outtypes = do
      dstblock <- getBlock (blocks args) lab
      let (_ : dstargtypes) = map snd (snd . entry $ dstblock)
      case tleq outtypes dstargtypes of
        Left s -> Left $ printf "Illegal exit from lab '%s' to lab '%s'. Parameter type mismatch. expected %s but found %s" (unwords . fst . entry . head . worklist $ args) lab (show dstargtypes) (show outtypes)
        Right _ -> Right ()

-- Just a small wrapper since this becomes unbearable to debug otherwise
tcinstr :: TCType (LInstr ())
tcinstr args instr = case tcinstr_ args instr of
  Left s -> Left $ printf "Failed to typecheck instruction '%s' with message: \n%s" (pprint instr) s
  Right x -> Right x

tcinstr_ :: TCType (LInstr ())
tcinstr_ args (Instr {op = op, args_read = ar, args_consumed = ac, args_produced = ap}) =
  do
    -- Check read/consumed:
    -- 1. not used before creation
    -- 2. not used after destruction
    -- 3. if cvar, matches recorded type(and existence but should be guaranteed during normal execution)
    readtypes <-
      mapM
        ( \(val, typ) -> case val of
            Imm a -> Right typ
            CVar vn -> usebefore vn >> useafter vn >> typematch vn typ >> Right typ
        )
        ar
    consumetypes <-
      mapM
        ( \(val, typ) -> case val of
            Imm a -> Right typ
            CVar vn -> usebefore vn >> useafter vn >> typematch vn typ >> Right typ
        )
        ac
    let consumed = getVNames ac
    -- Produced almost the same but checks non-duplicate
    producedtypes <-
      mapM
        ( \(val, typ) -> case val of
            Imm a -> Right typ
            CVar vn -> notusedbefore vn >> Right typ
        )
        ap
    let produced = getVNames ap
    -- Bind produced variables
    -- Note: Should 'technically' also unbind from env, but unnecessary
    let vtab_ =
          foldl
            ( \vt (val, typ) -> case val of
                Imm a -> vt
                CVar vn -> tbind vt vn typ
            )
            (vtable args)
            ap
    -- Finally check params match op
    ftyp <- getFunType op
    tcFunParams
      (FType readtypes consumetypes producedtypes)
      ftyp
    return
      args
        { vars_created = vars_created args ++ produced,
          vars_destroyed = vars_destroyed args ++ consumed,
          vtable = vtab_
        }
  where
    notusedbefore :: String -> Either String ()
    notusedbefore vn = case usebefore vn of
      Left s -> Right ()
      Right () -> Left $ printf "Variable '%s' already created" vn
    usebefore :: String -> Either String ()
    usebefore vn =
      if vn `notElem` vars_created args
        then Left $ printf "Variable '%s' used before creation" vn
        else Right ()
    useafter vn =
      if vn `elem` vars_destroyed args
        then Left $ printf "Variable '%s' used after destruction" vn
        else Right ()
    typematch vn vt = do
      vt_ <- tlookup (vtable args) vn
      if vt == vt_
        then Right ()
        else
          Left $
            printf
              "Variable '%s' used as '%s' but recorded as '%s'"
              vn
              (show vt)
              (show vt_)
    getFunType (PD pdef) = Right $ predefType pdef
    getFunType (UnCall fn) =
      case lookup fn (ftable args) of
        Just
          ( FType
              { fargs_read = fr,
                fargs_consumed = fc,
                fargs_produced = fp
              }
            ) -> return FType {fargs_read = fr, fargs_produced = fc, fargs_consumed = fp}
        Nothing -> Left $ printf "Tried to uncall unknown function '%s'" fn
    getFunType (Call fn) =
      case lookup fn (ftable args) of
        Just ft -> Right ft
        Nothing -> Left $ printf "Tried to call unknown function '%s'" fn

tcFunParams :: FunType -> FunType -> Either String ()
tcFunParams known recorded = do
  tleq (fargs_read known) (fargs_read recorded)
  tleq (fargs_consumed known) (fargs_consumed recorded)
  tleq (fargs_produced known) (fargs_produced recorded)

-- Typelist equals
tleq :: [LType] -> [LType] -> Either String ()
tleq (a : as) (b : bs)
  | a == b = tleq as bs
  | polymorphicBool && a == Bool && b == U64 = tleq as bs
  | polymorphicBool && b == Bool && a == U64 = tleq as bs
  | otherwise = Left $ printf "Type Mismatch '%s' is not '%s'" (pprint a) (pprint b)
tleq [] [] = Right ()
tleq [] _ = Left "Type arr length mismatch(left side)"
tleq _ [] = Left "Type arr length mismatch(right side)"

-- Checks
simpleAdd :: LProgram Int
simpleAdd =
  parseL4
    "function Add a:u \n\
    \\n\
    \Begin |> 0:0 b:u\n\
    \b:u |> + a:u |> c:u\n\
    \0:0 a:u c:u |> End\n\
    \"

-- Checks unconsumed
simpleNotDestroyed =
  parseL4
    "function Simp a:u\n\
    \\n\
    \Begin |> 0:0 b:u\n\
    \0:0 |> End\n\
    \"

-- >>> typeCheck simpleNotDestroyed
-- Left "Warning: Unconsumed arg b"

simpleEatRO =
  parseL4
    "function Simp a:u\n\
    \\n\
    \Begin |> 0:0 b:u\n\
    \0:0 a:u b:u|> End\n\
    \"

-- >>> typeCheck simpleEatRO
-- Left "Warning: RO arg a has been consumed"

-- Checks mismatched free variables
simpleMaybeDestroyed =
  parseL4
    "function Simp a:u\n\
    \\n\
    \Begin |> 0:0\n\
    \0:u |> + a:u |> c:u\n\
    \0:0 |> L1 L2\n\
    \\n\
    \L1 |> 0:0\n\
    \0:0 1:u |> L3\n\
    \\n\
    \L2 |> 0:0\n\
    \0:0 c:u |> L4\n\
    \\n\
    \L3 L4 |> 0:0 d:u\n\
    \0:0 d:u |> End\n\
    \"

-- >>> typeCheck simpleMaybeDestroyed
-- Left "Warning, free variable mismatch in jump to L4. Expected: [a c] but got: [a]"
