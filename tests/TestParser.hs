module TestParser (tests) where

import AST
import Parser
import System.IO
import Test.Tasty
import Test.Tasty.HUnit
import TestUtils
import Text.Parsec (parse)
import Text.Parsec.String (Parser)
import Text.Printf (printf)
import TypeCheck

testParser :: (Eq a) => (Show a) => Parser a -> a -> String -> Assertion
testParser parser expect inp =
  case parse parser "" inp of
    Right out -> assertEqual "" expect out
    Left errmsg -> assertFailure (show errmsg)

testParserFails :: (Eq a) => (Show a) => Parser a -> String -> Assertion
testParserFails parser inp =
  case parse parser "" inp of
    Right a -> assertFailure (show a)
    Left _ -> return ()

testParseDefs =
  let tpd = testParser parseDefs
      tpf = testParserFails parseDefs
   in testGroup
        "parseDefs"
        [ testCase "empty" $ tpd [] "",
          testCase "var" $ tpd [(CVar "a", U64)] "a:u",
          testCase "val" $ tpd [(Imm 10, U64)] "10:u",
          testCase "two" $ tpd [(CVar "a", U64), (CVar "b", Bool)] "a:u b:b",
          testCase "mix" $ tpd [(CVar "a", U64), (Imm 10, U64), (Imm 0, Null)] "a:u  10:u 0:0",
          testCase "mix" $ tpd [(Imm 0, U64), (CVar "x", Bool), (Imm 1, U64)] "0:u x:b 1:u",
          testCase "type not found" $ tpf "0:u64",
          testCase "errors propagate" $ tpf "10:u 0:u64 5:u",
          testCase "whitespace proper 1" $ tpf "10 :u",
          testCase "whitespace proper 2" $ tpf "10: u",
          testCase "whitespace proper 3" $ tpf "10 : u"
        ]

testParseOp =
  -- Just ensure it works
  let tpo = testParser parseOp
   in testCase "parseOp" $ do
        tpo (PD Plus) "+"
        tpo (PD Lt) "<"
        tpo (PD RotateL) "<<"

testParseInstr = testCase "Parse function call" $
  testParser
    parseInstr
    (Instr {op = Call "Fib2", args_read = [], args_produced = [(CVar "p1", U64), (CVar "p2", U64)], args_consumed = [(Imm 5, U64)]})
    "5:u |> call Fib2 |> p1:u p2:u\n"

testParseProgs =
  testGroup
    "Parse Progs"
    [testCase "simpleadd" testSimpleAdd, testCase "FibPair" testFibPair, testCase "TwoFuns" testTwoFuns]

testSimpleAdd = do
  h <- openFile "tests/programs/simpleadd.l4" ReadMode
  saddprog <- hGetContents h
  testParser
    parseProg
    [ ( "Add",
        [(CVar "a", U64)],
        [ Block
            { entry = (["Begin"], [(Imm 0, Null), (CVar "b", U64)]),
              instructions =
                [ Instr {op = PD Plus, args_read = [(CVar "a", U64)], args_produced = [(CVar "c", U64)], args_consumed = [(CVar "b", U64)]}
                ],
              exit = (["End"], [(Imm 0, Null), (CVar "c", U64)])
            }
        ]
      )
    ]
    saddprog

testFibPair = do
  h <- openFile "tests/programs/fibpair.l4" ReadMode
  fpairprog <- hGetContents h
  testParser
    parseProg
    [ ( "Fib2",
        [],
        [ Block
            { entry = (["Begin"], [(Imm 0, Null), (CVar "n", U64)]),
              instructions = [],
              exit = (["Fib2"], [(Imm 0, Null), (Imm 0, U64), (Imm 1, U64), (CVar "n", U64)])
            },
          Block
            { entry = (["Fib2", "L1"], [(CVar "c", Bool), (CVar "x", U64), (CVar "y", U64), (CVar "m", U64)]),
              instructions =
                [ Instr {op = PD Eq, args_read = [(Imm 0, U64), (CVar "x", U64)], args_consumed = [(CVar "c", Bool)], args_produced = [(Imm 1, Bool)]},
                  Instr {op = PD Lt, args_read = [(Imm 0, U64), (CVar "m", U64)], args_consumed = [(Imm 0, Bool)], args_produced = [(CVar "c1", Bool)]}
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
    fpairprog

testTwoFuns = do
  h <- openFile "tests/programs/twofuns.l4" ReadMode
  tfun <- hGetContents h
  let fbody = [Block {instructions = [], exit = (["End"], [(Imm 0, Null), (CVar "n", U64)]), entry = (["Begin"], [(Imm 0, Null), (CVar "n", U64)])}]
  testParser
    parseProg
    [ ("Fun1", [], fbody),
      ("Fun2", [], fbody)
    ]
    tfun

tests = [testParseDefs, testParseOp, testParseProgs, testParseInstr]
