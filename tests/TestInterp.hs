module TestInterp (tests) where

import AST
import Evaluator
import Printer (printProg, Printable (pprint))
import System.IO
import Test.Tasty
import Test.Tasty.HUnit
import TestUtils
import Text.Printf (printf)

runFunWithParams program fname rparams cparams = inEvaluationContext $ loadProg program >> callByName fname rparams cparams

testCall p f r c =
  case runFunWithParams p f r c of
    Left err ->
        let callrepr = Instr { op = Call f, args_read = map (\v -> (Imm v, U64)) r, args_consumed = map (\v -> (Imm v, U64)) c, args_produced = []}
        in assertFailure $ printf "During evaluation of '%s':\n%s" (pprint callrepr) (err)
    Right val -> return val

testBadCall p f r c =
  case runFunWithParams p f r c of
    Left err -> return err
    Right val -> assertFailure $ "Should fail but returns: " ++ show val

powtest = testCase "Power" $ do
  prog <- parseTestProg "power.l4"
  let callpow = testCall prog "Power"
  run1 <- callpow [2, 5] []
  assertEqual "2^5" [32] run1

multest = testCase "Multiplication" $ do
   prog <- parseTestProg "power.l4"
   let callmul = testCall prog "Mul"
   run1 <- callmul [3] [5]
   assertEqual "3*5" [15] run1
   run2 <- callmul [5] [3]
   assertEqual "5*3" [15] run2
   run3 <- callmul [5] [0]
   assertEqual "5*0" [0] run3
   badrun <- testBadCall prog "Mul" [0] [5]
   assertEqual "BadCall" "RuntimeError: Got 0 should be 1" (takeWhile (/= '\n') badrun)


fibtest = testCase "Fibonacci" $ do
  prog <- parseTestProg "fibpair.l4"
  case runFunWithParams prog "Fib2" [] [5] of
    Left err -> assertFailure err
    Right val -> assertEqual "Fifth fibonacci" [5, 8] val

tests = [fibtest, multest, powtest]
