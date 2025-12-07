{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Main where

import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import Control.Monad.Combinators.Expr
import Data.Text as T
import Data.Void
import Data.Mod

import Preprocessor (loadExpressions)

data Expr
  = IntLit Integer
  | Add Expr Expr
  | Sub Expr Expr
  | Mul Expr Expr
  | Div Expr Expr
  | Neg Expr
  | Pow Expr Expr
  deriving (Show, Eq)

type Parser = Parsec Void Text

symbol :: Text -> Parser Text
symbol = string

integer :: Parser Integer
integer = L.decimal

parens :: Parser a -> Parser a
parens = between (symbol "(") (symbol ")")

term :: Parser Expr
term = choice
  [ parens expr        -- ( expr )
  , IntLit <$> integer
  ]

-- Tablica operatorów określa siłę wiązania i łączność (im wyżej, tym silniejszy)
operatorTable :: [[Operator Parser Expr]]
operatorTable =
  [
    [Prefix (Neg <$ symbol "-")], -- syntactic sugar `-a` to `(p-a)` - dlatego najwyżej

    -- InfixN brak łączności "nie wolno składać potęg" (2 ^ 3 ^ 4 jest niedozwolone)
    [ InfixN (Pow <$ symbol "^")],
    
    -- InfixL to łączność lewostronna (1 * 2 * 3 -> (1 * 2) * 3)
    [ InfixL (Mul <$ symbol "*")
    , InfixL (Div <$ symbol "/") 
    ]
  
  , 
    [ InfixL (Add <$ symbol "+")
    , InfixL (Sub <$ symbol "-")
    ]
  ]

expr :: Parser Expr
expr = makeExprParser term operatorTable

parser :: Parser Expr
parser = expr <* eof

type ModP = Mod 1234577 -- Definicja typu modulo 1234577

eval :: Expr -> Either String ModP
eval expression = case expression of
  IntLit n -> Right (fromInteger n)   -- Operacje w ciele ModP
  
  Add a b -> do
    x <- eval a
    y <- eval b
    Right (x + y)
    
  Sub a b -> do
    x <- eval a
    y <- eval b
    Right (x - y)
    
  Mul a b -> do
    x <- eval a
    y <- eval b
    Right (x * y)
    
  Div a b -> do
    x <- eval a
    y <- eval b
    if y == 0 
      then Left "Error: Division by Zero"
      else Right (x / y)
      
  Pow a b -> do
    x <- eval a
    y <- eval b
    Right (x ^% (unMod y))
      
  Neg a -> do
    x <- eval a
    Right (negate x)


-- AST do notacji postfiksowej (odwrotnej polskiej)
toPostfix :: Expr -> String
toPostfix expression = case expression of
  IntLit n -> show n
  Add a b  -> Prelude.unwords [toPostfix a, toPostfix b, "+"]
  Sub a b  -> Prelude.unwords [toPostfix a, toPostfix b, "-"]
  Mul a b  -> Prelude.unwords [toPostfix a, toPostfix b, "*"]
  Div a b  -> Prelude.unwords [toPostfix a, toPostfix b, "/"]
  Pow a b  -> Prelude.unwords [toPostfix a, toPostfix b, "^"]
  Neg (IntLit n) -> show (1234577 - n)
  Neg a          -> Prelude.unwords [toPostfix a, "Neg"] -- fallback jakby negacja była złożona


red :: String -> String
red str = "\ESC[31m" ++ str ++ "\ESC[0m"

runAndEval :: Text -> IO ()
runAndEval input = do
  putStrLn $ "---| Input: " ++ T.unpack input ++ " |---"
  case parse parser "" input of
    Left bundle -> putStr $ red (errorBundlePretty bundle)
    Right ast -> do
      putStrLn $ "Postfix: " ++ toPostfix ast
      putStrLn $ "AST: " ++ show ast
      case eval ast of
        Left err -> putStrLn $ red err
        Right n  -> putStrLn $ "Result:  " ++ show n
  putStrLn ""

main :: IO ()
main = do

    exprs <- loadExpressions "input.txt"
    mapM_ runAndEval exprs