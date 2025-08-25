{-# HLINT ignore "Use tuple-section" #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Evaluator.EM where

import AST
import Control.Monad (ap, liftM)
import Data.Functor ((<&>))
import Evaluator.Defs
import Printer (pprint)
import Text.Printf (printf)
import Util

newtype Evaluator a = Eval {runEval :: EvalState -> (Either InterpException a, EvalState)}

instance Monad Evaluator where
  return = pure
  (>>=) m f = Eval $ \s ->
    case runEval m s of
      (Left ex, s_) -> (Left ex, s_)
      (Right a, s_) ->
        runEval (f a) s_

instance Functor Evaluator where
  fmap = liftM

instance Applicative Evaluator where
  pure a = Eval $ \s -> (Right a, s)
  (<*>) = ap

-- Utility functions
getState :: Evaluator EvalState
getState = Eval $ \s -> (Right s, s)

getStateComp :: (EvalState -> b) -> Evaluator b
getStateComp f = getState <&> f

modify :: (EvalState -> EvalState) -> Evaluator ()
modify f =
  Eval $ \s ->
    (Right (), f s)

-- Error Functions
rterr :: String -> Evaluator a
rterr err = Eval $ \s -> (Left $ RuntimeError err, s)

nierr err = Eval $ \s -> (Left $ NotImplementedError err, s)

iperr err = Eval $ \s -> (Left $ InterpreterError err, s)

inerr err = Eval $ \s -> (Left $ IndexError err, s)

-- Use this to control what information gets carried across function calls
-- notably: Memory and function table
pushStackFrame :: Evaluator ()
pushStackFrame =
  Eval $ \s ->
    let sf =
          SF
            { _vt = vtable s,
              _fun = function s,
              _caller = curInstruction s
            }
        newstack = sf : stack s
     in ( Right (),
          s
            { vtable = [],
              function = ("EmptyStackFrame", [], []),
              stack = newstack,
              curInstruction = Nothing
            }
        )

popStackFrame :: Evaluator ()
popStackFrame =
  Eval $ \s ->
    let (sf : stacktail) = stack s
     in ( Right (),
          s
            { vtable = _vt sf,
              function = _fun sf,
              curInstruction = _caller sf
            }
        )

inEvaluationContext :: Evaluator a -> Either String a
inEvaluationContext evaluator =
  let initialState = defaultEvalState
   in case runEval evaluator initialState of
        (Right a, _) -> Right a
        (Left err, state) -> Left $ printf "%s\n%s" (showException err) (pprint state)

withDefaultEvalContext :: Evaluator a -> Either String (a, EvalState)
withDefaultEvalContext evaluator =
  let initialState = defaultEvalState
   in case runEval evaluator initialState of
        (Right a, state) -> Right (a, state)
        (Left err, state) -> Left $ printf "%s\n%s" (showException err) (pprint state)
