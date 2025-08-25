module TestPE (tests) where

import AST
import Control.Monad.Except (runExcept)
import Control.Monad.State (execStateT, runStateT)
import Data.List
import Debug.Trace (trace)
import Evaluator (defaultEvalState, loadProg, runEval)
import qualified PE.BindingTimeAnal as BTA
import qualified PE.PPSpec as PP
import Printer (printProg)
import System.IO
import Test.Tasty
import Test.Tasty.HUnit
import TestUtils
import Text.Printf (printf)
import Util

liftEither (Left err) = assertFailure (show err)
liftEither (Right val) = return val

testBTEvalFun fun =
  return . BTA.findDivision fun

divFromStor :: Store PP.PPTyp -> BTA.BTStore
divFromStor =
  map
    ( \(vn, val) ->
        case val of
          PP.S _ -> (vn, BTA.S)
          PP.D _ -> (vn, BTA.D)
    )

testSimpleAdd = testCase "SimpleAdd" $ do
  fun : _ <- parseTestProg "simpleadd.l4"
  division <- testBTEvalFun fun [("a", BTA.S), ("b", BTA.D)]
  assertEqual "A" (Right BTA.S) (mlookup division "a")
  assertEqual "B" (Right BTA.D) (mlookup division "b")
  assertEqual "C" (Right BTA.D) (mlookup division "c")

testPower = testCase "Power" $ do
  fun : _ <- parseTestProg "power.l4"
  division <- testBTEvalFun fun [("x", BTA.S), ("p", BTA.D)]
  assertEqual "x: S, p: D" (Right BTA.D) (mlookup division "p1")
  division <- testBTEvalFun fun [("x", BTA.D), ("p", BTA.S)]
  assertEqual "x: D, p: S" (Right BTA.S) (mlookup division "p1")

testTwoPassBta = testCase "Two pass BTA" $ do
  fun : _ <- parseTestProg "btachallenge.l4"
  simpdivision <- testBTEvalFun fun [("x", BTA.S), ("y", BTA.S)]
  twopassdivision <- testBTEvalFun fun [("x", BTA.S), ("y", BTA.D)]
  assertEqual "Simple" (Right BTA.S) (mlookup simpdivision "n")

defaultES = do
  prog <- parseTestProg "power.l4"
  let (retval, es) = runEval (loadProg prog) defaultEvalState
  liftEither retval
  return es

runSpec ins = do
  let testStor = [("a", PP.S 5), ("b", PP.S 10), ("c", PP.S 0), ("x", PP.D "x"), ("y", PP.D "y"), ("z", PP.D "z")]
  let testdiv = divFromStor testStor
  est <- defaultES
  let runSpecState = PP.defaultPPState {PP.estate = est, PP.division = testdiv, PP.vtable = testStor}
  liftEither $ PP.runPPEval (PP.specInstr ins) runSpecState

cleanVNames instr@Instr {args_read = ar, args_consumed = ac, args_produced = ap} =
  instr {
     args_read = cleanArgList ar,
     args_produced = cleanArgList ap,
     args_consumed = cleanArgList ac
  }
 where
  cleanArgList [] = []
  cleanArgList ((Imm a, t): rest) = (Imm a, t): cleanArgList rest
  cleanArgList ((CVar vn, t): rest) = (CVar $ origVn vn, t): cleanArgList rest

origVn [] = ""
origVn ('_' : '_' : vns) = ""
origVn (c : vns) = c : origVn vns
--
-- >>> origVn "ABX"
-- "ABX"
--
--
-- >>> cleanVNames ( Instr { op = PD Plus, args_read = [(CVar "x", U64)], args_consumed = [(Imm 10, U64)], args_produced = [(CVar "z__0", U64)] })
-- Instr {op = PD Plus, args_read = [(CVar "x",U64)], args_consumed = [(Imm 10,U64)], args_produced = [(CVar "z",U64)]}

testSpecInstr =
  testGroup "SpecInstr" $
    [ testCase "All Static" $ do
        let ins =
              ( Instr
                  { op = PD Plus,
                    args_read = [(CVar "a", U64)],
                    args_consumed = [(CVar "b", U64)],
                    args_produced = [(CVar "c", U64)]
                  }
              )
        (val, s) <- runSpec ins
        assertEqual "Removed" Nothing val
        cval <- liftEither $ mlookup (PP.vtable s) "c"
        assertEqual "C is right" (PP.S 15) cval,
      testCase "Read Static" $ do
        let ins =
              ( Instr
                  { op = PD Plus,
                    args_read = [(CVar "a", U64)],
                    args_consumed = [(CVar "y", U64)],
                    args_produced = [(CVar "z", U64)]
                  }
              )
        let target =
              ( Instr
                  { op = PD Plus,
                    args_read = [(Imm 5, U64)],
                    args_consumed = [(CVar "y", U64)],
                    args_produced = [(CVar "z", U64)]
                  }
              )
        (val_, s) <- runSpec ins
        val <- case val_ of
          Nothing -> assertFailure "Removed unremoveable Instr"
          Just a -> return $ cleanVNames a
        assertEqual "Specialized" (target) val
        cval <- liftEither $ mlookup (PP.vtable s) "z"
        assertEqual "z is dynamic" (PP.D "z__0") cval,
      testCase "Consume Static" $ do
        let ins =
              ( Instr
                  { op = PD Plus,
                    args_read = [(CVar "x", U64)],
                    args_consumed = [(CVar "b", U64)],
                    args_produced = [(CVar "z", U64)]
                  }
              )
        let target =
              ( Instr
                  { op = PD Plus,
                    args_read = [(CVar "x", U64)],
                    args_consumed = [(Imm 10, U64)],
                    args_produced = [(CVar "z", U64)]
                  }
              )
        (val_, s) <- runSpec ins
        val <- case val_ of
          Nothing -> assertFailure "Removed unremoveable Instr"
          Just a -> return $ cleanVNames a
        assertEqual "Specialized" (target) val
        cval <- liftEither $ mlookup (PP.vtable s) "z"
        assertEqual "Z is dynamic" (PP.D "z__0") cval,
      testCase "All Dynamic" $ do
        let ins =
              ( Instr
                  { op = PD Plus,
                    args_read = [(CVar "x", U64)],
                    args_consumed = [(CVar "y", U64)],
                    args_produced = [(CVar "z", U64)]
                  }
              )
        (val_, s) <- runSpec ins
        val <- case val_ of
          Nothing -> assertFailure "Removed unremoveable Instr"
          Just a -> return $ cleanVNames a
        assertEqual "Specialized" (ins) val,
      testCase "Call Static" $ do
        let ins =
              ( Instr
                  { op = Call "Mul",
                    args_read = [(CVar "a", U64)],
                    args_consumed = [(CVar "b", U64)],
                    args_produced = [(CVar "c", U64)]
                  }
              )
        (val, s) <- runSpec ins
        assertEqual "Removed" Nothing val
        cval <- liftEither $ mlookup (PP.vtable s) "c"
        assertEqual "C is right" (PP.S 50) cval
    ]

simplePPStore = [("a", PP.S 5), ("b", PP.S 10), ("c", PP.S 0), ("x", PP.D "x"), ("y", PP.D "y"), ("z", PP.D "z")]

-- Case
-- a = 10
-- b = D
-- d = a + b
-- x = a + 8
-- c = a == x
testDivision = [("a", BTA.S), ("b", BTA.D), ("d", BTA.D), ("x", BTA.S), ("c", BTA.S)]
testInitStore = [("a", PP.S 10)]
testBlock =
  Block
    { entry = (["Begin"], [(Imm 0, U64), (CVar "b", U64)]),
      exit = (["Lab1", "Lab2"], [(CVar "c", U64), (CVar "n", U64), (Imm 8, U64)]),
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



testUtilFuns =
  testGroup
    "Utility functions"
    [ testCase "Uniform Store" $ assertEqual "" (PP.uniformStoreRepr simplePPStore) (PP.uniformStoreRepr . reverse $ simplePPStore)
    ]

tests = [testSimpleAdd, testTwoPassBta, testPower, testSpecInstr, testUtilFuns]
