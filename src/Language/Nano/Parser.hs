{-# LANGUAGE TupleSections #-}

module Language.Nano.Parser (
  parseExpr
) where

import Data.Functor.Identity (Identity)
import Text.Parsec
import Text.Parsec.String (Parser)
import Text.Parsec.Expr (Operator(..), Assoc(..), buildExpressionParser)
-- set of common token parsers 
import qualified Text.Parsec.Token as Tok
import Text.Parsec.Language (emptyDef)
import Control.Monad (void)
import Language.Nano.Types -- assumes you have Expr, EBin, EVar, etc. defined here

-- Lexer definition
lexer :: Tok.TokenParser ()
lexer = Tok.makeTokenParser style
  where
    ops = ["\\", "->", "=", "+", "-", "*", "&&", "||", "==", "/=", "<", "<=", ":", ","] 
    names = ["let", "in", "case", "of", "if", "then", "else", "true", "false", "True", "False"]
    style = emptyDef {
      Tok.commentLine     = "--",
      Tok.reservedOpNames = ops,   -- resevedOp only accepts these inputs 
      Tok.reservedNames   = names, -- reserved only accepts these inputs
      Tok.identStart      = letter,
      Tok.identLetter     = alphaNum <|> oneOf "_'"
    }

-- Token parsers
-- identifier :: Parser String
identifier = Tok.identifier lexer       -- variable / function names
-- reserved :: Parser ()
reserved   = Tok.reserved lexer         -- let, in, if, etc
-- reservedOp :: Parser ()
reservedOp = Tok.reservedOp lexer       -- +, *, ==, etc
-- parens :: Parser a -> Parser a
parens     = Tok.parens lexer           -- (3+4)
-- brackets :: Parser a -> Parser a
brackets   = Tok.brackets lexer         -- [1,2,3]
-- commaSep :: Parser [a]
commaSep   = Tok.commaSep lexer         -- 1,2,3
-- semiColonSep :: Parser [a]
semiColonSep1 p = p `sepBy1` symbol ";"  -- parse one or more for cases
-- integer :: Parser Integer 
integer    = Tok.natural lexer          -- 42, 0
-- whiteSpace :: Parser ()
whiteSpace = Tok.whiteSpace lexer       -- skips spaces / tabs, etc
-- symbol :: Parser String
symbol     = Tok.symbol lexer           -- ;, :, ->

parseExpr :: String -> Expr
-- parse :: Parsec s () a -> SourceName -> s -> Either ParseError a
parseExpr input = case parse parser "<input>" input of
  Left err -> error ("Parse error: " ++ show err)
  Right e  -> e
  where
    parser = do
      res <- topLevelOrExpr
      eof
      return res

topLevelOrExpr :: Parser Expr
topLevelOrExpr = do
  -- try topLevel first; if it fails, parse exprParser
  tryTopLevel <|> tryExpr
  where
    tryTopLevel = do
      tl <- try topLevel
      return tl
    tryExpr = do
      e <- exprParser
      return e

-- Top-level binding parser
topLevel :: Parser Expr
topLevel = do
  name <- identifier
  reservedOp "="
  expr <- exprParser
  return expr

-- Expression parser
exprParser :: Parser Expr
-- Parsec buildExpressionParser automatically gives you correctly parenthesized AST
exprParser = buildExpressionParser table term

-- Operator table (by precedence)
table :: [[Operator String () Identity Expr]]
table =
  [ [ binary "*"  (EBin Mul) AssocLeft ]
  -- +, - equal precedence
  , [ binary "+"  (EBin Plus) AssocLeft
    , binary "-"  (EBin Minus) AssocLeft ]
  , [ binary ":"  (EBin Cons) AssocRight ]
  -- equality operators equal precedence
  , [ binary "==" (EBin Eq) AssocNone
    , binary "/=" (EBin Ne) AssocNone
    , binary "<"  (EBin Lt) AssocNone
    , binary "<=" (EBin Le) AssocNone]
  , [ binary "&&" (EBin And) AssocRight ]
  , [ binary "||" (EBin Or) AssocRight ]
  ]

-- returns infix operator parser that buildExprParser uses
-- parse Op, then return constructor function, ignoring output of first
binary name fun assoc = Infix (do {_ <- reservedOp name; return fun}) assoc

-- term parser
term :: Parser Expr

term = choice -- try parsers in order
  [ try letExpr
  , try ifExpr
  , try lamExpr
  , try caseExpr
  , try listExpr
  , try appExpr
  ]

-- Atoms (numbers, variables, parenthesized, etc.)
atom :: Parser Expr
atom = choice
  [ do 
        reserved "true" 
        return (EBool True)
  , do 
        reserved "false"
        return (EBool False)
  , do 
        reserved "True" 
        return (EBool True)
  , do 
        reserved "False"
        return (EBool False) 
  , do 
        n <- integer
        return (EInt (fromInteger n))
  , do 
        name <- identifier
        return (EVar name) -- variable
  , parens exprParser
  ]

-- Parsec: many1 :: Parser a -> Parser [a]
-- Parses 1 or more occurrences of a pattern

-- Function application (left-associative)
appExpr :: Parser Expr
appExpr = do
  -- (a 5) and (f g h) are valid, but (5) is not a valid application
  atoms <- many1 atom       
  --  foldl but with non-empty list
  return (foldl1 EApp atoms) -- foldl to avoid infinite recursion

-- Parsec: many :: Parser a -> Parser [a]
-- Parses zero or more occurrences of a pattern

-- Let expressions
letExpr :: Parser Expr
letExpr = do
  reserved "let"
  name <- identifier
  -- both let x = 2 (0 args) and let f x y = x + y (many args) are valid
  args <- many identifier
  reservedOp "="
  rhs <- exprParser
  reserved "in"
  body <- exprParser
  return (ELet name (mkLam args rhs) body)

-- Lambda expressions
lamExpr :: Parser Expr
lamExpr = do
  reservedOp "\\"
  -- (\x -> true) and (\x y -> true) are valid, but (\ -> true) is not
  args <- many1 identifier
  reservedOp "->"
  body <- exprParser
  return (mkLam args body)

-- If expressions
ifExpr :: Parser Expr
ifExpr = do
  reserved "if"
  cond <- exprParser
  reserved "then"
  t <- exprParser
  reserved "else"
  f <- exprParser
  return (EIf cond t f)

-- lists
listExpr :: Parser Expr
listExpr = do
              elements <- brackets (commaSep exprParser)
              return (foldr (EBin Cons) ENil elements)

-- Helper to build multi-arg lambda
mkLam :: [Id] -> Expr -> Expr
mkLam []     e = e
mkLam (x:xs) e = ELam x (mkLam xs e)

-- cases for pattern matching
caseExpr :: Parser Expr
caseExpr = do
  reserved "case"
  e <- exprParser
  reserved "of"
  -- parse 1 or more caseBranch entries separated by ";"
  branches <- semiColonSep1 caseBranch
  return (ECase e branches)

-- helper function
caseBranch :: Parser (Pattern, Expr)
caseBranch = do
  pat <- patternParser
  reservedOp "->"
  expr <- exprParser
  return (pat, expr)

-- pattern parser
patternParser :: Parser Pattern
patternParser = pnil <|> pcons <|> pvar
  where
    pnil = do 
      symbol "[]"
      return (PNil)
    pcons = do
      x <- identifier
      reservedOp ":"
      xs <- identifier
      return (PCons x xs)
    pvar = do
      x <- identifier
      return (PVar x)