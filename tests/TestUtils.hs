module TestUtils where

import Parser (parseM)
import System.IO
import Test.Tasty.HUnit
import Text.Printf (printf)

parseTestProg s = do
  simplf <- openFile ("tests/programs/" ++ s) ReadMode
  simplt <- hGetContents simplf
  case parseM simplt of
    Left err -> assertFailure $ printf "Failed to parse %s with:\n%s" s err
    Right p -> return p


