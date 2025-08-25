{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use camelCase" #-}
module Main (main) where

import AST
import Control.Exception
-- import Data.Functor

import Control.Monad
import Control.Monad.Except (ExceptT, MonadError (catchError, throwError), runExceptT)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.State (StateT, evalStateT, get, gets, put)
import Data.List (isPrefixOf)
import Data.Maybe (mapMaybe)
import qualified Evaluator as EV
import qualified PE.JumpElimination as JE
import qualified PE.PPSpec as PP
import PE.PostProcess (cleanupNames)
import Parser (parseFname, parseInstr, parseM)
import Predefs (predefType)
import Printer
import System.IO
import System.IO.Error
import Text.Parsec (letter, lower, many, parse, string)
import Text.Parsec.Error (errorMessages, messageString)
import Text.ParserCombinators.Parsec (Parser, between, char, digit, eof, many1, runParser, sepBy, skipMany, skipMany1, string, (<|>))
import Text.Printf
import TypeCheck (tcFunParams, tcinstr, typeCheck)
import Util

data Except
  = Quit
  | ParseErr String
  | CodeErr String
  | TCErr String
  | JEErr String
  | IPError EV.InterpException EV.EvalState
  | InputErr IOError
  | SpecErr PP.PPErr

instance Show Except where
  show Quit = "Bye"
  show (ParseErr err) = "[ParseErr] " ++ err
  show (CodeErr err) = "[CodeErr] " ++ err
  show (TCErr err) = "[TCErr] " ++ err
  show (JEErr err) = "[JumpEliminationErr] " ++ err
  show (IPError err errst) = printf "[IPError] %s\nState at termination: %s" (show err) (pprint errst)
  show (InputErr err) = "[InputErr] " ++ show err
  show (SpecErr err) = "[SpecializerErr]" ++ show err

instance Exception Except

data ReplState = REPLSt
  { evalST :: EV.EvalState,
    specOpts :: PP.SpecOptions
  }

defaultReplState =
  REPLSt
    { evalST = EV.defaultEvalState,
      specOpts = PP.defaultSpecOpts
    }

type Repl_T = ExceptT Except (StateT ReplState IO)

-- Run an evaluator in context of
liftE :: EV.Evaluator a -> Repl_T a
liftE m =
  get >>= \s ->
    let (a, s_) = EV.runEval m (evalST s)
     in case a of
          (Left err) -> throwError $ IPError err s_
          (Right a) -> put (s {evalST = s_}) >> return a

-- LiftIO into Repl_T
rLiftIO :: IO a -> Repl_T a
rLiftIO f = do
  result <- liftIO . try $ f
  case result of
    Left err -> throwError . InputErr $ err
    Right a -> return a

rGetLine :: Repl_T (String, String)
rGetLine =
  do
    liftIO $ putStr "\n>>> " >> hFlush stdout
    l <- liftIO getLine
    -- This writes the entered line back to the screen;
    -- Intended to handle e.g. cat or echo being piped in
    liftIO $ putStr "\ESC[F" >> putStr ">>> " >> putStr l >> putChar '\n'

    let (h, t) = break (== ' ') . lstrip $ l
    return (h, drop 1 t)
  where
    lstrip [] = ""
    lstrip (' ' : l) = lstrip l
    lstrip ('\t' : l) = lstrip l
    lstrip l = l

main = do
  evalStateT (runExceptT repl) defaultReplState `catch` \err ->
    if isEOFError err
      then do
        putStrLn "\nBye"
        return . Right $ ()
      else do
        printf "Repl threw unhandled error: %s\n" (show err)
        main

repl :: Repl_T ()
repl =
  do
    line <- rGetLine
    uncurry handleCmd line
    repl
    `catchError` errHandler
  where
    errHandler :: Except -> Repl_T ()
    errHandler Quit = liftIO $ printf "Bye\n"
    errHandler err = do
      liftIO $ printf "Encountered an exception during execution:\n%s\n" (show err)
      repl

handleCmd :: String -> String -> Repl_T ()
handleCmd prefix cmd
  | prefix == "" && cmd == "" = return ()
  | "--" `isPrefixOf` prefix = return ()
  -- # Load a program into mem
  | prefix == "load" = do
      progtext <- rLiftIO $ openFile cmd ReadMode >>= hGetContents
      prog <- handleEither ParseErr $ parseM progtext
      verbose <- gets (PP._debugtrace . specOpts)
      when (verbose) (liftIO $ putStrLn (pprint prog))
      typeCheckedProg <- handleEither TCErr $ typeCheck prog
      liftE (EV.loadProg prog)
      -- Just print out something to the user
      liftIO $ putStr "Loaded with functions:\n"
      liftIO $
        mapM_
          ( \fun@(fname, _, _) ->
              do
                case funType fun of
                  Left err -> error "TypeChecker should catch this. If this error ever trips, I will move to the woods"
                  Right ft -> printf "%s: %s\n" fname (pprint ft)
          )
          prog
  -- # PrettyPrint a function
  | prefix == "print" = do
      fun <- liftE (EV.getStateComp EV.ftable >>= \ft -> EV.mWrapUtil $ mlookup ft cmd)
      let pretty = pprint fun
       in liftIO $ putStr pretty

  -- # PrettyPrint a function type
  | prefix == "type" = do
      fun <- liftE (EV.getStateComp EV.ftable >>= \ft -> EV.mWrapUtil $ mlookup ft cmd)

      let (Right ftyp) = funType fun
          pretty = pprint ftyp
       in liftIO $ putStrLn pretty
  | prefix == "vtab" = do
      s <- gets (EV.vtable . evalST)
      liftIO . printf "%s\n" $ pprint s
  | prefix == "call" = do
      (fname, rargs, cargs) <- parseCallCmd cmd
      results <- liftE $ EV.callByName fname rargs cargs
      liftIO . printf "$ %s\n" $ show results
  | prefix == "spec" = do
      (fname, rstor) <- parseSpecCmd cmd
      -- Enter new stack frame to avoid polluting vtable and the like
      liftE EV.pushStackFrame
      -- Set up state for progpoint spec
      es <- gets evalST
      opts <- gets specOpts
      let ppstate =
            PP.defaultPPState
              { PP.estate = es,
                PP.options = opts
              }
      case PP.runPPEval (PP.specFun fname rstor) ppstate of
        -- Remember to pop stack frame :'')
        Left err -> do
          liftE EV.popStackFrame
          throwError $ SpecErr err
        Right (newFun@(newFname, _, _), _) -> do
          -- Print it out, then bind it
          liftIO (putStr . pprint $ newFun)
          liftE $ do
            EV.popStackFrame
            -- Currently this overwrites previously specialized funs
            EV.fbind newFname newFun
  | prefix == "specSimple" = do
      (fname, rstor) <- parseSpecCmd cmd
      let vars_known = map fst rstor
      f@(fname, fargs, fblocks) <- liftE (EV.getStateComp EV.ftable >>= \ft -> EV.mWrapUtil $ mlookup ft fname)
      -- Handle dynamic RO arguments and consumed vars
      begBlock <- handleEither CodeErr $ getBegin fblocks
      let cargs = snd . entry $ begBlock
      let dynStore =
            mapMaybe
              ( \(val, _) ->
                  case val of
                    Imm _ -> Nothing
                    CVar vn ->
                      if vn `elem` vars_known
                        then Nothing
                        else Just (vn, PP.D vn)
              )
              (fargs ++ cargs)
      -- Handle consumed vars
      let specStore = dynStore ++ rstor
      (specfn, specargs, specblocks) <- handleEither SpecErr $ PP.specSimpleFun (fname, fargs, fblocks) specStore
      -- TODO: Should bind it to repl context
      -- liftE $ (modify $ \s -> s {ftable
      newblocks <- handleEither JEErr $ JE.runJumpElimination specblocks

      let cleanFun = (specfn, specargs, newblocks)
      -- let cleanFun = cleanupNames (specfn, specargs, newblocks)

      liftIO $ putStr . pprint $ cleanFun
  | prefix == "trace" = do
      newOpt <- case cmd of
        "on" -> return True
        "off" -> return False
        _ -> throwError $ ParseErr "usage: trace [on/off]"
      s <- get
      put $
        s
          { specOpts = ((specOpts s) {PP._debugtrace = newOpt})
          }
  | prefix == "set" = do
      let optStr = (takeWhile (/= ' ') cmd)
      option <- case readOptName (optStr) of
        Just opt -> return opt
        Nothing -> throwError . ParseErr $ printf "Option \"%s\" not recognized" optStr
      let valStr = takeWhile (/= ' ') . drop 1 . dropWhile (/= ' ') $ cmd
      newVal <- case valStr of
        "on" -> return True
        "off" -> return False
        _ -> throwError $ ParseErr "usage: set [option] [on/off]"
      s <- get
      sOpts <- gets specOpts
      let sOpts_ = changeOpt optStr sOpts newVal
      put $
        s {
            specOpts = sOpts_
        }
  | prefix == "printMem" = do
    let pointer = (read :: String -> Int) cmd
    size <- liftE $ EV.memlength pointer
    values <- liftE $ mapM (EV.memread pointer)  [0..size - 1]
    liftIO $ putStrLn ("$ " ++ show values)
  | prefix == "quit" = throwError Quit
  -- If no command, try to parse this as an instruction
  | otherwise = do
      let inString = prefix ++ ' ' : cmd ++ "\n"
      instr <- case parse parseInstr "Repl" inString of
        Left err -> do
          throwError . ParseErr $ printf "I don't know how to handle '%s %s'" prefix cmd
        Right instr -> return instr
      -- It is an instruction,
      -- typecheck, eval, then print produced
      ftyp <- case op instr of
        PD pd -> return $ predefType pd
        Call fn -> do
          fun <- liftE $ EV.flookup fn
          handleEither TCErr $ funType fun
        UnCall fn -> do
          fun <- liftE $ EV.iflookup fn
          handleEither TCErr $ funType fun
      handleEither TCErr $ tcFunParams ftyp (instrType instr)
      liftE $ EV.evalInstr instr
      let ap = args_produced instr
      results <- liftE $ mapM EV.getTVal ap
      liftIO . printf "$ %s\n" . show $ results

readOptName "debugtrace" = Just PP._debugtrace
readOptName "specBothWays" = Just PP._specBothWays
readOptName "divMultiPass" = Just PP._divMultiPass
readOptName "allowInvalidJumps" = Just PP._allowInvalidJumps
readOptName "doJumpElim" = Just PP._doJumpElim
readOptName "doNameCleanup" = Just PP._doNameCleanup
readOptName _ = Nothing

changeOpt "debugtrace" sopts newVal = sopts { PP._debugtrace = newVal }
changeOpt "specBothWays" sopts newVal = sopts { PP._specBothWays = newVal }
changeOpt "divMultiPass" sopts newVal = sopts { PP._divMultiPass = newVal }
changeOpt "allowInvalidJumps" sopts newVal = sopts { PP._allowInvalidJumps = newVal }
changeOpt "doJumpElim" sopts newVal = sopts { PP._doJumpElim = newVal }
changeOpt "doNameCleanup" sopts newVal = sopts { PP._doNameCleanup = newVal }

-- | Format: call fname consumedargs readargs
parseCallCmd :: String -> Repl_T (String, [EV.ProgType], [EV.ProgType])
parseCallCmd cmd = do
  case parse cmdParser "Repl" cmd of
    -- Left parseErr -> throwError . ParseErr . unlines . map messageString $ errorMessages parseErr
    Left err -> throwError . ParseErr . show $ err
    Right parsed -> return parsed
  where
    cmdParser = do
      skipMany $ char ' '
      fname <- parseFname
      conargs <- parseArray
      readargs <- parseArray
      eof
      return (fname, readargs, conargs)
    ign = skipMany (char ' ' <|> char '\t')
    lexe p = p <* ign
    number = lexe $ read <$> many1 digit
    parseArray = do
      between (lexe $ char '[') (lexe $ char ']') $ sepBy number (lexe $ char ',')

parseSpecCmd :: String -> Repl_T (String, Store PP.PPTyp)
parseSpecCmd cmd = do
  case parse cmdParser "Repl" cmd of
    Left err -> throwError . ParseErr . show $ err
    Right parsed -> return parsed
  where
    cmdParser = do
      skipMany $ char ' '
      fname <- parseFname
      specargs <- many1 specArg
      eof
      return (fname, specargs)
    specArg = do
      v <- lower
      v_ <- lexe $ many (letter <|> digit)
      lexe $ char '='
      num <- number
      return (v : v_, PP.S num)
    ign = skipMany (char ' ' <|> char '\t')
    lexe p = p <* ign
    number = lexe $ read <$> many1 digit
    parseArray = do
      between (lexe $ char '[') (lexe $ char ']') $ sepBy number (lexe $ char ',')

