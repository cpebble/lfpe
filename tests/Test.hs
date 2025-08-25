
import Test.Tasty
import Test.Tasty.HUnit

import Data.List
import Data.Ord

import TestTypeCheck as TC
import TestParser as TP
import TestInterp as TI
import TestPE as TE

tctests = testGroup "Type checking tests" TC.tests
tptests = testGroup "Parsing Tests" TP.tests
titests = testGroup "Interpreter tests" TI.tests
tetests = testGroup "Partial Evaluation tests" TE.tests
tests = testGroup "L4 tests" [tctests, tptests, titests, tetests]

main :: IO ()
main = defaultMain $ localOption (mkTimeout 1000000) Main.tests
