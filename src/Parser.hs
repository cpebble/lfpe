module Parser
  ( parseL4,
    parseM,
    parseType,
    parseDefs,
    parseOp,
    parseBlock,
    parseInstr,
    parseFname,
    parseFunc,
    parseProg,
  )
where

import AST
import Data.Functor
import Predefs
import Text.ParserCombinators.Parsec
import Text.Printf (printf)
import Debug.Trace (trace)

parseL4 :: String -> LProgram Int
parseL4 s = case parse_ s of
  Left msg -> error (show msg)
  Right prog -> prog

showErrMsg :: String -> ParseError -> String
showErrMsg prog perr =
  let spos = errorPos perr
      sline = sourceLine spos - 1
      scol = sourceColumn spos
      pline = if sline < length (lines prog)
              then (lines prog) !! sline
              else (lines prog) !! (sline - 1)
      pcolarrow = replicate 13 ' ' ++ replicate (scol - 1) '-' ++ ['^']
   in printf "[ParseError] %s\n%s\n%s" pline pcolarrow (show perr)

parseM :: String -> Either String (LProgram Int)
parseM s = case parse_ s of
  Left msg -> Left $ showErrMsg s msg
  Right prog -> Right prog

-- Helper function for ignores(and seps)
ign = skipMany (comment <|> char ' ' <|> char '\t' <?> "whitespace")

eol = many1 $ char '\n'

--
-- Parse a comment
comment = do
  try $ string "{-"
  manyTill anyChar (try $ string "-}")
  -- optional eol
  return ' '

arrow = symbol "|>"

-- Custom since we can't really use Parsec.Token
symbol s = string s <* ign

lexe p = p <* ign

parseType = do
  tstring <- lexe $ many (letter <|> digit <?> "type")
  case tstring of
    "u" -> return U64
    "b" -> return Bool
    "bool" -> return Bool
    "c" -> return Char
    "char" -> return Char
    "p" -> return Pointer
    "0" -> return Null
    _ -> unexpected $ "type " ++ tstring

parseDefs :: Parser (LArgList Int)
parseDefs = many parseDef
  where
    parseDef =
      do
        imm <- many digit
        let imm_ = (read :: String -> Int) imm
        char ':'
        typ <- parseType
        return (Imm imm_, typ)
        <|> do
          vn <- vname
          char ':'
          typ <- parseType
          return (CVar vn, typ)
        <?> "declaration"

parseOp =
  symbol "call"
    *> (Call <$> parseFname)
      <|> symbol "uncall"
    *> (UnCall <$> parseFname)
      <|> let choices = map (\n -> try (symbol n $> PD (parsePredef n))) predefNames
           in choice choices
  where
    parsePredef s =
      let (Just pd) = readPredef s in pd

parseBlock :: Parser (LBlock Int)
parseBlock = do
  en <- parseEntry
  instrs <- many (try parseInstr)
  ex <- parseExit
  return $ Block en instrs ex
  where
    parseEntry = do
      inlabels <- many1 parseFname
      symbol "|>"
      args <- parseDefs -- Consider checking for validity here
      eol
      return (inlabels :: [Label], args) <?> "A"

    parseExit =
      do
        args <- parseDefs
        arrow
        outlabels <- many1 parseFname
        eol
        return (outlabels, args)
        <?> "Malformed exit"

parseInstr =
  do
    arrow
    op <- parseOp
    args_read <- parseDefs
    arrow
    args_produced <- parseDefs
    eol
    return $ Instr op args_read [] args_produced
   <|> do
    args_consumed <- parseDefs
    arrow
    op <- parseOp
    args_read <- parseDefs
    arrow
    args_produced <- parseDefs
    eol
    return $ Instr op args_read args_consumed args_produced
    <?> "Instr"

vname = do
  x <- lower
  xs <- lexe $ many (letter <|> digit)
  return $ x : xs

parseFname = do
  x <- upper
  xs <- lexe $ many (letter <|> digit)
  return $ x : xs

parseFunc :: Parser (LFunc Int)
parseFunc = do
  symbol "function"
  fname <- parseFname
  fargs <- parseDefs
  eol
  blocks <- many1 (try parseBlock_)
  return (fname, fargs, blocks)
 where
  parseBlock_ =
   parseBlock
   <|> do
    ign
    skipMany1 eol
    parseBlock_


parseProg :: Parser (LProgram Int)
parseProg = ign *> many1 (ign *> skipMany (lexe eol) *> parseFunc)

parse_ input = parse parseProg "" input
