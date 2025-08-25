module TestTypeCheck (tests) where

import AST (FunType (..), LType (..))
import Parser (parseM)
import Printer (printProg)
import System.IO
import Test.Tasty
import Test.Tasty.HUnit
import TestUtils
import Text.Printf (printf)
import TypeCheck
import Util (funType)

testtc tc = case typeCheck tc of
  Left msg -> assertFailure msg
  Right prog -> return ()

-- Positive test
posTest s = testCase s $ parseTestProg s >>= testtc

postests = [posTest "simpleadd.l4", posTest "fibpair.l4", posTest "twofuns.l4", posTest "power.l4"]

testNegatives =
  let negtest s = testCase s $ do
        tprog <- parseTestProg s
        case typeCheck tprog of
          Left _ -> return ()
          Right prog -> assertFailure $ "Negative typecheck succeeded:\n" ++ printProg prog
   in testGroup
        "Negative tests"
        [ negtest "tcneg1.l4",
          negtest "tcneg2.l4",
          negtest "tcneg3.l4",
          negtest "tcneg4.l4",
          negtest "twobadfuns.l4"
        ]

testFunTypes =
  let testFunType s exp = testCase s $ do
        sadd <- parseTestProg (s ++ ".l4")
        case funType . head $ sadd of
          Left err -> assertFailure err
          Right ft ->
            assertEqual s exp ft
   in testGroup
        "Function Type Parsing"
        [ testFunType
            "simpleadd"
            FType
              { fargs_read = [U64],
                fargs_produced = [U64],
                fargs_consumed = [U64]
              },
          testFunType
            "fibpair"
            FType
              { fargs_read = [],
                fargs_produced = [U64, U64],
                fargs_consumed = [U64]
              }
        ]

tests = [testGroup "Positive tests" postests, testNegatives, testFunTypes]
