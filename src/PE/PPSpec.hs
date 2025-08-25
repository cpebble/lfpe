-- Program Point Specialization
module PE.PPSpec (specSimpleFun, specFun, specInstr, SpecOptions (..), defaultSpecOpts, PPErr, PPTyp (..), runPPEval, PPState (..), defaultPPState, uniformStoreRepr) where

import AST
import Control.Monad
import Control.Monad.Except (Except, handleError, runExcept, throwError, tryError)
import Control.Monad.State
import Control.Monad.Writer (tell)
import Data.Functor ((<&>))
import Data.List (elemIndex, sortBy)
import Data.Maybe (catMaybes, mapMaybe)
import qualified Debug.Trace as T
import Evaluator (ProgType, EvalState, InterpException, defaultEvalState, Evaluator, runEval)
import qualified Evaluator as E
import Evaluator.Interp (evalOp)
import Invert (invert, invertBlock)
import qualified PE.BindingTimeAnal as BTA
import qualified PE.JumpElimination as JE
import qualified PE.PostProcess as PostProcess
import Printer
import Text.Printf
import Util

data SpecOptions = SPOpts
  { -- \| Whether to output debug information
    _debugtrace :: Bool,
    -- \| Whether to run `inv . spec . inv . spec $ f`
    _specBothWays :: Bool,
    -- \| Whether to let inversion affect divisions
    _divMultiPass :: Bool,
    -- \| Allow invalid jumps to exist
    _allowInvalidJumps :: Bool,
    -- \| To avoid uncaught loops
    _maxNewVals :: Int,
    -- \| Whether to run JumpElimination
    _doJumpElim :: Bool,
    -- \| Whether to run Name Cleanup
    _doNameCleanup :: Bool
  }
  deriving (Show)

defaultSpecOpts =
  SPOpts
    { _debugtrace = False,
      _specBothWays = False,
      _divMultiPass = True,
      _allowInvalidJumps = True,
      _maxNewVals = 400,
      _doJumpElim = True,
      _doNameCleanup = True
    }

getOpt :: (SpecOptions -> a) -> PPEval a
getOpt opt = gets (opt . options)

debugtrace = getOpt _debugtrace

specBothWays = getOpt _specBothWays

divMultiPass = getOpt _divMultiPass

allowInvalidJumps = getOpt _allowInvalidJumps

maxNewVals = getOpt _maxNewVals

pptrace s = debugtrace >>= \p -> when p $ T.trace ("\nTrace: " ++ s) $ return ()

pprintTrace src s =
  debugtrace >>= \p -> when p $ T.trace ("\nTrace[" ++ src ++ "]: " ++ pprint s) $ return ()

data PPTyp = S ProgType | D String
  deriving (Show, Eq)

instance Printable PPTyp where
  pFun (S val) = tell $ printf "S %d" val
  pFun (D vn) = tell $ printf "D %s" vn

data PPState = PPS
  { vtable :: Store PPTyp,
    division :: BTA.BTStore,
    estate :: EvalState,
    evalerrs :: [InterpException],
    varCounter :: Int,
    blocks :: [LBlock ProgType],
    _log :: [String],
    options :: SpecOptions
  }
  deriving (Show)

defaultPPState =
  PPS
    { vtable = [],
      division = [],
      estate = defaultEvalState,
      evalerrs = [],
      varCounter = 0,
      blocks = [],
      _log = [],
      options = defaultSpecOpts
    }

data PPErr
  = EvalErr InterpException
  | VarError String
  | VarNotInDiv String
  | SpecErr String
  | JumpErr Label
  | AssertErr ProgType ProgType String
  | MalformedError String
  | PostProcessError String
  deriving (Show)

type PPEval = StateT PPState (Except PPErr)

runPPEval :: PPEval a -> PPState -> Either PPErr (a, PPState)
-- runPPEval m = runExcept . runStateT m
runPPEval m st = do
  (a, pps) <- runExcept $ runStateT m st
  when (_debugtrace . options $ pps) (T.trace ("Output Log: " ++ show (_log pps)) $ return ())
  return (a, pps)

evalPPEval m st = case runPPEval m st of
  Left e -> Left e
  Right a -> Right $ fst a

-- Run an evaluator in context of PPEval
liftE :: Evaluator a -> PPEval a
liftE m = do
  pps <- get
  let (a, es_) = runEval m (estate pps)
  case a of
    Right a -> do
      put $ pps {estate = es_}
      return a
    Left err -> do
      let errs = _log pps
      put $ pps {_log = show err : errs}
      throwError $ EvalErr err

-- Run an evaluator in context of PPEval
-- Allow for failure
liftEFail :: Evaluator a -> PPEval (Maybe a)
liftEFail m = do
  pps <- get
  let (a, es_) = runEval m (estate pps)
  case a of
    Right a -> do
      put $ pps {estate = es_}
      return $ Just a
    Left err -> do
      let errs = evalerrs pps
      put $ pps {evalerrs = err : errs}
      return Nothing

vlookup :: String -> PPEval PPTyp
vlookup vn =
  do
    vtab <- gets vtable
    case mlookup vtab vn of
      Left err -> throwError $ VarError vn
      Right val -> return val

vbind :: String -> PPTyp -> PPEval ()
vbind vn val =
  modify
    ( \s ->
        let vtab = vtable s
            vtab_ = mbind vtab vn val
         in s {vtable = vtab_}
    )

vunbind :: String -> PPEval ()
vunbind vn =
  modify
    ( \s ->
        let vtab = vtable s
            vtab_ = munbind vtab vn
         in s {vtable = vtab_}
    )

logErr :: String -> PPEval ()
logErr err = do
  s <- get
  put $ s {_log = err : _log s}

-- Need to redefine these from
static :: LVal ProgType -> PPEval Bool
static (Imm _) = return True
static (CVar vn) =
  gets division >>= \division ->
    case mlookup division vn of
      Left _ -> throwError $ VarNotInDiv vn
      Right BTA.S -> return True
      Right BTA.D -> return False

statics :: [LVal ProgType] -> PPEval Bool
statics [] = return True
statics (lval : lvals) =
  do
    stat <- static lval
    if stat
      then statics lvals
      else return False

-- If statics args then this returns a list of progtype
-- Will fail
getStaticArgList :: LArgList ProgType -> PPEval [ProgType]
getStaticArgList = mapM getStaticArg

getStaticArg (Imm a, _) = return a
getStaticArg (CVar vn, _) = do
  arg <- vlookup vn
  case arg of
    S val -> return val
    D _ -> do
      gets division >>= pprintTrace "Static arg fail"
      gets vtable >>= pprintTrace ""
      throwError . SpecErr $ printf "Var %s believed to be static, but unknown" vn

specArg (Imm a, typ) = return (Imm a, typ)
specArg (CVar vn, typ) = do
  arg <- vlookup vn
  case arg of
    S val -> return (Imm val, typ)
    D vname -> return (CVar vname, typ)

consumeArgs :: LArgList ProgType -> PPEval ()
consumeArgs [] = return ()
consumeArgs ((Imm _, _) : ls) = consumeArgs ls
consumeArgs ((CVar vn, _) : ls) = vunbind vn >> consumeArgs ls

specInstr :: LInstr ProgType -> PPEval (Maybe (LInstr ProgType))
specInstr instr@Instr {op = op, args_read = ar, args_consumed = ac, args_produced = ap} = do
  statread <- statics . map fst $ ar
  statcons <- statics . map fst $ ac
  statprod <- statics . map fst $ ap
  if statread && statcons && statprod
    then removeInstr
    else replaceStatics
  where
    removeInstr = do
      -- Fetch all static values
      rvals <- getStaticArgList ar
      cvals <- getStaticArgList ac
      pvals <- liftE $ evalOp op rvals cvals
      -- Unbind consumed variables
      consumeArgs ac
      -- Bind produced
      mapM_
        ( \(val, arg) ->
            case fst arg of
              Imm a ->
                when (a /= val) (throwError $ AssertErr a val (pprint instr))
              CVar vn -> vbind vn (S val)
        )
        $ zip pvals ap
      return Nothing
    replaceStatics = do
      -- Specialize arguments as much as possible
      rargs <- mapM specArg ar
      cargs <- mapM specArg ac
      ap_ <- mapM bindDyns ap
      pargs <- mapM specArg ap_
      -- Remove consumed args from state
      consumeArgs cargs
      return . Just $
        Instr
          { op = op,
            args_read = rargs,
            args_consumed = cargs,
            args_produced = pargs
          }
    bindDyns (Imm v, typ) = return (Imm v, typ)
    bindDyns (CVar vn, typ) =
      do
        vn_ <- mknewvname vn
        vbind vn (D vn_)
        -- Return original, since we'll put this into specArg later
        return (CVar vn, typ)

specBlock :: Label -> [PPTyp] -> Store PPTyp -> PPEval (LBlock ProgType, [(Label, [PPTyp], Store PPTyp)])
specBlock blabel blockargs store = do
  bls <- gets blocks
  block <- case getBlock bls blabel of
    Left err -> throwError $ JumpErr blabel
    Right bl -> return bl
  pprintTrace "specBlock" block
  pptrace (show blockargs)
  -- Bind the relevant state
  modify (\s -> s {vtable = store})
  -- Specialize the entry
  newEntry <- specBlockEntry block store

  -- Spec all the instructions within block b
  newMaybeInstrs <- mapM specInstr $ instructions block
  let newInstrs = catMaybes newMaybeInstrs

  -- Figure out where we're going
  let (labs_, exparms) = exit block
  exargs <- mapM handleExitArg (exparms)
  -- Static exit arguments can be fixed
  let (labs, newExitArgs) = case exargs of
        (Imm i, t) : tail -> ([labs_ !! i], (Imm 0, t) : tail)
        (CVar vn, t) : tail -> (labs_, (CVar vn, t) : tail)
  -- Consume exit args
  consumeArgs newExitArgs
  newS <- gets vtable
  let newExitLabs = map (mknewlab newS) labs
  -- Extract pptyps from calculated parameters
  jmpparams <-
    mapM
      ( \(lval, _) -> case lval of
          Imm val -> return $ S val
          CVar vn -> vlookup vn
      )
      (drop 1 exparms)
  let newConfigs = map (\lab -> (lab, jmpparams, newS)) labs
  return
    ( Block
        { instructions = newInstrs,
          entry = newEntry,
          exit = (newExitLabs, newExitArgs)
        },
      newConfigs
    )
  where
    -- Handle specializing block entry
    specBlockEntry block store = do
      let (inlabs, selector : inparms) = entry block
      -- Handle static selector
      isStaticSelect <- static . fst $ selector
      (newlabs_, newSelector) <- mkStaticEntry isStaticSelect inlabs selector
      -- newSelector <- bindSelect isStaticSelect block
      let newlabs = map (mknewlab store) newlabs_

      newInParms <- mapM (uncurry bindBlockArg) $ zip blockargs inparms
      return (newlabs, newSelector : newInParms)
    mkStaticEntry isS inlabs selector
      | isS = do
          -- something
          --
          i <- case elemIndex blabel inlabs of
            Nothing -> error "wrong label/block comparison"
            Just i -> return i
          case selector of
            (Imm i_, t) ->
              when (i /= i_) $ throwError (AssertErr i i_ blabel)
            (CVar vn, t) -> vbind vn (S i)
          return ([inlabs !! i], (Imm 0, snd selector))
      | otherwise = genNewTypedVal selector >>= \newS -> return (inlabs, newS)
    mknewInlabs isS selector labs
      | isS = do
          labIndex <- getStaticArg selector
          undefined
      | otherwise = return $ map (mknewlab store) labs
    bindBlockArg :: PPTyp -> (LVal ProgType, LType) -> PPEval (LVal ProgType, LType)
    bindBlockArg (S val) cvar@(CVar vn, t) =
      do
        isS <- static (CVar vn)
        if isS
          then vbind vn (S val) >> return (Imm val, t)
          else genNewTypedVal cvar
    bindBlockArg (D _) cvar@(CVar vn, t) = genNewTypedVal cvar
    bindBlockArg (S val) (Imm val_, t)
      | val == val_ = return (Imm val_, t)
      | otherwise = throwError $ AssertErr val_ val ("Block Arguments")
    -- I'm fairly sure this isn't an error
    bindBlockArg (D vn) (Imm val_, t) = return (Imm val_, t)
    handleExitArg (Imm val, ltyp) = return (Imm val, ltyp)
    handleExitArg (CVar vn, ltyp) = do
      s <- vlookup vn
      case s of
        S val -> return (Imm val, ltyp)
        D vn -> return (CVar vn, ltyp)

-- Simple Function Specialization
specSimpleFun :: LFunc ProgType -> Store PPTyp -> Either PPErr (LFunc ProgType)
specSimpleFun f@(_, _, fblocks) st =
  let dState = defaultPPState
      findDivFun =
        if _divMultiPass . options $ dState
          then BTA.findDivision
          else BTA.findDivisionSinglePass
   in do
        let div = findDivFun f $ makeInitialDivision st
        -- Run the specialization forwards
        let initState =
              dState
                { vtable = st,
                  division = div,
                  estate = defaultEvalState,
                  blocks = fblocks
                }
        (lfun, pstate) <- runPPEval (runWorklist f) initState
        if not (_specBothWays . options $ pstate)
          then return lfun
          else do
            runPPEval (pprintTrace "specSimpleFun(specialized)" lfun) pstate
            -- Invert the result, specialize that
            let (fn, ifarg, invblocks) = invert lfun
            runPPEval (pprintTrace "specSimpleFun(inverted)" (fn, ifarg, invblocks)) pstate
            newBBlock <- handleEither MalformedError $ getBegin invblocks
            let newInit =
                  foldl
                    ( \div (lval, t) -> case lval of
                        CVar vn -> (vn, D vn) : div
                        Imm _ -> div
                    )
                    st
                    (snd . entry $ newBBlock)
            runPPEval (pprintTrace "specSimpleFun" newInit) pstate
            let div_ = findDivFun (fn, ifarg, invblocks) $ makeInitialDivision newInit -- (vtable pstate)
            let invState =
                  pstate
                    { division = div_,
                      estate = defaultEvalState,
                      blocks = invblocks
                    }
            (_, newfarg, newblocks) <- evalPPEval (runWorklist ("Inv" ++ fn, ifarg, invblocks)) invState
            -- Invert once more to get the correct direction
            return $ invert ("Spec" ++ fn, newfarg, newblocks)
  where
    runWorklist :: LFunc ProgType -> PPEval (LFunc ProgType)
    runWorklist f@(fn, fargs, fblocks) =
      do
        gets division >>= pprintTrace "runWorklist"
        liftE $ E.loadProg [f]
        entryargs <- beginArgs fblocks
        inits <- gets vtable
        result <- worklist [("Begin", entryargs, inits)] []
        -- Remove static func arguments
        newFnArgs <- mapM (specArg) fargs
        newFnArgsFiltered <- filterM (fmap not . static . fst) newFnArgs
        return (fn, newFnArgsFiltered, reverse result)
    beginArgs :: [LBlock ProgType] -> PPEval [PPTyp]
    beginArgs blocks =
      case getBegin blocks of
        Left err -> throwError $ MalformedError err
        Right Block {entry = (_, _ : bargs)} -> return $ map (const (D "Entry")) bargs

-- | Specialize a function; assuming a state already exists
specFun :: String -> Store PPTyp -> StateT PPState (Except PPErr) (LFunc ProgType)
specFun fname store = do
  fun <- liftE $ E.flookup fname

  modify (\s -> s {vtable = store, varCounter = 0})
  gets estate
  -- Make produced and consumed args D
  ap <- handleEither MalformedError $ functionProducedVals fun
  ac <- handleEither MalformedError $ functionConsumedVals fun
  mapM_ genNewTypedVal (ap ++ ac)
  -- Make unknown read-only vars D
  let ar = functionROVals fun
  mapM_ handleROVal ar
  -- Get the division
  initStore <- gets vtable
  let initDiv = makeInitialDivision initStore
  divFun <-
    divMultiPass >>= \p ->
      return $
        if p
          then BTA.findDivision
          else BTA.findDivisionSinglePass

  -- Setup for running worklist
  let rundiv = divFun fun initDiv
  modify (\s -> s {division = rundiv, blocks = fBlocks fun})
  pprintTrace "SpecFun: Division" rundiv

  beginArgs <- makeBeginArgs ac
  -- Assemble function arguments after calculating statics
  newFnArgs <- mapM specArg ar
  newFnArgsFiltered <- filterM (fmap not . static . fst) newFnArgs
  -- Run the algo
  newBlocks <- worklist [("Begin", beginArgs, initStore)] []
  spb <- specBothWays
  finalBlocks <-
    if spb
      then do
        pptrace "Inverting"
        -- Invert the blocks
        let invBlocks = map invertBlock newBlocks
        -- Clean up the state after previous run
        modify (\s -> s {vtable = []})
        ap <- handleEither MalformedError $ functionProducedVals ("", [], invBlocks)
        ac <- handleEither MalformedError $ functionConsumedVals ("", [], invBlocks)
        mapM_ genNewTypedVal (ap ++ ac)
        let ar = functionROVals fun
        mapM_ handleROVal ar
        pprintTrace "SpecFun: Inverted read" ar
        pprintTrace "SpecFun: Inverted consumed" ac
        invStore <- gets vtable
        let newDiv = divFun ("", ar, invBlocks) $ makeInitialDivision invStore
        pprintTrace "SpecFun: Inverted Division" newDiv
        pprintTrace "SpecFun: Inverted Store" invStore
        -- Setup for another worklist run
        modify
          ( \s ->
              s
                { vtable = invStore,
                  division = newDiv,
                  blocks = invBlocks
                }
          )
        newbBlock <- handleEither SpecErr $ getBegin invBlocks
        pptrace "Get ready to rumble"
        beginArgs <- makeBeginArgs (snd . entry $ newbBlock)
        map invertBlock <$> worklist [("Begin", beginArgs, invStore)] []
      else return . reverse $ newBlocks

  let speccedFun = ("Spec" ++ fname, newFnArgsFiltered, finalBlocks)
  pprintTrace "specFun: New Function" speccedFun
  -- PostProcess and cleanup
  jumpelimBlocks <- runJumpElim finalBlocks
  pptrace "Done jump elimination"
  runCleanup ("Spec" ++ fname, newFnArgsFiltered, jumpelimBlocks)
  where
    runJumpElim blocks = do
      pred <- getOpt _doJumpElim
      pptrace $ printf "JumpElim setting: %s" (show pred)
      if pred
       then handleEither PostProcessError $ JE.runJumpElimination blocks
       else return blocks
    runCleanup fun = do
      pred <- getOpt _doNameCleanup
      if pred
       then return $ PostProcess.cleanupNames fun
       else return fun
    makeBeginArgs =
      mapM
        ( \(lval, _) -> case lval of
            Imm i -> return (S i)
            CVar vn -> vlookup vn
        )
    handleROVal (Imm _, _) = return ()
    handleROVal val@(CVar vn, _) = do
      vt <- gets vtable
      case mlookup vt vn of
        Right _ -> return ()
        Left err -> do
          vbind vn (D vn)

makeInitialDivision :: Store PPTyp -> BTA.BTStore
makeInitialDivision [] = []
makeInitialDivision ((vn, S _) : div) = (vn, BTA.S) : makeInitialDivision div
makeInitialDivision ((vn, D _) : div) = (vn, BTA.D) : makeInitialDivision div

-- A function that produces the same string representation
-- independent of store ordering
uniformStoreRepr :: Store PPTyp -> String
uniformStoreRepr stor =
  let sortedstore = sortBy (\(a, _) (b, _) -> compare a b) stor
      reprs = mapMaybe ppentryRepr sortedstore
   in join reprs
  where
    join [] = ""
    join [s] = s
    join (s : ss) = s ++ "_" ++ join ss
    pptypRepr (D vn) = "D"
    pptypRepr (S a) = show a
    ppentryRepr (vn, S a) = Just $ vn ++ "-" ++ show a
    ppentryRepr (vn, D n) = Nothing

mknewvname :: String -> PPEval String
mknewvname vn = do
  i <- gets varCounter
  mnv <- maxNewVals
  when (i > mnv) (throwError $ SpecErr "Too many new variables made")
  modify $ \s -> s {varCounter = i + 1}
  return $ vn ++ "__" ++ show i

-- (simple) Variable generator
genNewVar vn = do
  vn_ <- mknewvname vn
  vbind vn (D vn_)
  return vn_

-- Helper function to avoid nested cases
genNewVal (Imm v) = return (Imm v)
genNewVal (CVar vn) = genNewVar vn >>= \vn_ -> return (CVar vn_)

genNewTypedVal (val, t) = genNewVal val >>= \val_ -> return (val_, t)

mknewlab :: Store PPTyp -> Label -> String
mknewlab st lab
  | lab == "Begin" = "Begin"
  | lab == "End" = "End"
  | lab == "Abyss" = "Abyss"
  | otherwise = '_' : lab ++ "__" ++ uniformStoreRepr st

type Worklist = [(Label, Store PPTyp)]

worklist :: [(Label, [PPTyp], Store PPTyp)] -> [LBlock ProgType] -> PPEval [LBlock ProgType]
worklist [] residuals = return residuals
worklist ((blab, bargs, bstor) : wlist) residuals
  | hasProcessed = worklist wlist residuals
  | otherwise = do
      result <- tryError $ specBlock blab bargs bstor
      case result of
        Left (JumpErr lab) -> do
          ignore <- allowInvalidJumps
          if ignore
            then do
              logErr ("Invalid Jump ignored: " ++ lab)
              worklist wlist residuals
            else throwError (JumpErr lab)
        Left err -> throwError err
        Right (residual, newprods) -> worklist (wlist ++ newprods) $ residual : residuals
  where
    hasProcessed =
      let uniqlab = mknewlab bstor blab
       in blab == "End"
            || any (\Block {entry = (labs, _)} -> uniqlab `elem` labs) residuals

-- Case
-- a = 10
-- b = D
-- d = a + b
-- x = a + 8
-- c = a == x
testDivision = [("a", BTA.S), ("b", BTA.D), ("d", BTA.D), ("x", BTA.S), ("c", BTA.S)]

testInitStore = [("a", S 10)]

testBlock =
  Block
    { entry = (["Begin"], [(Imm 0, U64), (CVar "b", U64)]),
      exit = (["Lab1", "Lab2"], [(CVar "c", U64), (CVar "x", U64), (Imm 8, U64)]),
      instructions =
        [ ( Instr
              { op = PD Plus,
                args_read = [(CVar "a", U64)],
                args_consumed = [(CVar "b", U64)],
                args_produced = [(CVar "d", U64)]
              }
          ),
          ( Instr
              { op = PD Plus,
                args_read = [(CVar "a", U64)],
                args_consumed = [(Imm 8, U64)],
                args_produced = [(CVar "x", U64)]
              }
          ),
          ( Instr
              { op = PD Eq,
                args_read = [(CVar "a", U64), (CVar "x", U64)],
                args_consumed = [(Imm 0, U64)],
                args_produced = [(CVar "c", U64)]
              }
          )
        ]
    }

testInitState = defaultPPState {division = testDivision, blocks = [testBlock]}

x = runPPEval (specBlock "Begin" [D "b"] testInitStore) testInitState

-- >>> x
x__ =
  ( Block
      { entry = (["Begin"], [(CVar "b0", U64)]),
        instructions =
          [ Instr {op = PD Plus, args_read = [(Imm 10, U64)], args_consumed = [(CVar "b0", U64)], args_produced = [(CVar "d1", U64)]}
          ],
        exit = (["_Lab1__a-10_b-D_c-0_d-D_x-18", "_Lab2__a-10_b-D_c-0_d-D_x-18"], [(Imm 0, U64), (Imm 18, U64), (Imm 8, U64)])
      },
    [ ("Lab1", [S 18, S 8], [("c", S 0), ("x", S 18), ("d", D "d1"), ("b", D "b0"), ("a", S 10)]),
      ("Lab2", [S 18, S 8], [("c", S 0), ("x", S 18), ("d", D "d1"), ("b", D "b0"), ("a", S 10)])
    ]
  )

x_ =
  ( Block
      { entry = (["Begin"], [(CVar "b", U64)]),
        instructions =
          [ Instr {op = PD Plus, args_read = [(Imm 10, U64)], args_consumed = [(CVar "b", U64)], args_produced = [(CVar "d", U64)]}
          ],
        exit = (["_Lab1__a-10_b-D_c-0_x-18", "_Lab2__a-10_b-D_c-0_x-18"], [(Imm 0, U64), (Imm 18, U64), (Imm 8, U64)])
      },
    [ ("Lab1", [S 18, S 8], [("c", S 0), ("x", S 18), ("b", D "b"), ("a", S 10)]),
      ("Lab2", [S 18, S 8], [("c", S 0), ("x", S 18), ("b", D "b"), ("a", S 10)])
    ]
  )
