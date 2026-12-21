module Part7.Lang where

import Control.Applicative (Alternative (..))
import Data.Char (isAlpha, isAlphaNum, isDigit)
import Part7.Ast (BinOp (..), Exp (..), FuncCall (..), LitVal (..), Program, UnarOp (..))
import Part7.Parser (Parser (..), chainl1, enclosed, satisfy, sepBy, stringP, stringUntil, symbol, token)
import Util (notImplementedYet)

parse :: String -> Either String Program
parse = notImplementedYet

parens :: Parser a -> Parser a
parens p = symbol "(" *> p <* symbol ")"

brackets :: Parser a -> Parser a
brackets p = symbol "[" *> p <* symbol "]"

isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_'

ident :: Parser String
ident = token ((:) <$> satisfy isIdentStart <*> stringUntil isIdentChar)

stringVal :: Parser String
stringVal = stringUntil (/= '"')

intVal :: Parser Int
intVal = token $ do
  digits <- stringUntil isDigit
  if null digits
    then fail "Expected integer"
    else pure (read digits)

boolVal :: Parser Bool
boolVal = token $ do
  val <- (True <$ stringP "true") <|> (False <$ stringP "false")
  notIdentChar
  pure val
  where
    notIdentChar =
      Parser $ \s -> case s of
        (c : _) | isIdentChar c -> Left "Expected word boundary"
        _ -> Right (s, ())

litVal :: Parser LitVal
litVal =
  (LitStr <$> token (enclosed stringVal '"' '"'))
    <|> (LitInt <$> intVal)
    <|> (LitBool <$> boolVal)

-- | Пришлось погуглить, как быть с левосторонней рекурсией (
-- грамматика, которую я переношу, написана под yacc bison)
binLevel :: [(String, BinOp)] -> Parser Exp -> Parser Exp
binLevel ops next = chainl1 next opParser
  where
    opParser = foldr (<|>) empty [BinOpExp op <$ symbol s | (s, op) <- ops]

expression :: Parser Exp
expression = orExpr
  where
    orExpr = binLevel [("||", Or)] andExpr
    andExpr = binLevel [("&&", And)] cmpExpr
    cmpExpr = binLevel [("<", Less), (">", Grtr), ("==", Eq), ("!=", Neq)] addExpr
    addExpr = binLevel [("+", Add), ("-", Sub)] mulExpr
    mulExpr = binLevel [("*", Mul), ("/", Div)] modExpr
    modExpr = binLevel [("%", Mod)] unaryExpr

unaryExpr :: Parser Exp
unaryExpr =
  (UnarOpExp Minus <$> (symbol "-" *> unaryExpr))
    <|> (UnarOpExp Not <$> (symbol "!" *> unaryExpr))
    <|> postfixExpr

postfixExpr :: Parser Exp
postfixExpr = primaryExpr >>= more
  where
    more e =
      (callSuffix e >>= more)
        <|> (subscriptSuffix e >>= more)
        <|> pure e
    callSuffix e = CallExp . FuncCall e <$> parens (sepBy expression (symbol ","))
    subscriptSuffix e = SubscriptExp e <$> brackets expression

primaryExpr :: Parser Exp
primaryExpr =
  parens expression
    <|> (LitExp <$> litVal)
    <|> (IdExp <$> ident)
