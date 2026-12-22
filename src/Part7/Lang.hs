module Part7.Lang where

import Control.Applicative (Alternative (..))
import Data.Char (isAlpha, isAlphaNum, isDigit)
import Part7.Ast (BinOp (..), Block, Decl (..), Exp (..), Func (Func), FuncCall (..), LitVal (..), Param (..), Program (Program), Statement (..), Type (..), UnarOp (..))
import Part7.Parser (Parser (..), chainl1, enclosed, eofP, satisfy, sepBy, sepBy1, spaces, stringP, stringUntil, symbol, token)

parse :: String -> Either String Program
parse s = case runParser program s of
  Right (_, prog) -> Right prog
  Left err -> Left err

parens :: Parser a -> Parser a
parens p = symbol "(" *> p <* symbol ")"

brackets :: Parser a -> Parser a
brackets p = symbol "[" *> p <* symbol "]"

braces :: Parser a -> Parser a
braces p = symbol "{" *> p <* symbol "}"

isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_'

keywords :: [String]
keywords = ["while", "if", "else", "return", "int", "bool", "string", "void", "true", "false"]

ident :: Parser String
ident = token $ do
  name <- (:) <$> satisfy isIdentStart <*> stringUntil isIdentChar
  if name `elem` keywords
    then fail ("Unexpected keyword: " ++ name)
    else pure name

stringVal :: Parser String
stringVal = stringUntil (/= '"')

intVal :: Parser Int
intVal = token $ do
  digits <- stringUntil isDigit
  if null digits
    then fail "Expected integer"
    else pure (read digits)

keyword :: String -> Parser ()
keyword s = token $ do
  stringP s
  Parser $ \rest -> case rest of
    (c : _) | isIdentChar c -> Left "Expected word boundary"
    _ -> Right (rest, ())

boolVal :: Parser Bool
boolVal = (True <$ keyword "true") <|> (False <$ keyword "false")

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

typeV :: Parser Type
typeV = (IntType <$ keyword "int") <|> (BoolType <$ keyword "bool") <|> (StringType <$ keyword "string") <|> (parens funcType)

voidT :: Parser Type
voidT = (VoidType <$ keyword "void")

funcType :: Parser Type
funcType =
  FunctionType
    <$> ( ((:) <$> (typeV <* symbol "-") <*> funcTypeGeneral)
            <|> ( do
                    t1 <- voidT
                    symbol "-"
                    t2 <- funcTypeRes
                    return $ t1 : t2 : []
                )
        )

funcTypeRes :: Parser Type
funcTypeRes = typeV <|> voidT

funcTypeGeneral :: Parser [Type]
funcTypeGeneral =
  ( do
      t1 <- typeV
      symbol "-"
      t2 <- funcTypeGeneral
      return $ t1 : t2
  )
    <|> (: [])
    <$> funcTypeRes

funcParam :: Parser Param
funcParam = Param <$> typeV <*> ident

funcDecl :: Parser Decl
funcDecl = Decl <$> funcTypeRes <*> ident <*> (parens $ sepBy funcParam $ symbol ",")

function :: Parser Func
function = Func <$> funcDecl <*> ((symbol ";" *> pure Nothing) <|> (Just <$> block))

program :: Parser Program
program = Program <$> (spaces *> many function <* eofP)

block :: Parser Block
block =
  braces (many statement)
    <|> ((: []) <$> statement)

statement :: Parser Statement
statement =
  assignStmt
    <|> whileStmt
    <|> returnStmt
    <|> ifStmt
    <|> subscriptAssignStmt
    <|> callStmt

assignStmt :: Parser Statement
assignStmt =
  ( do
      t <- typeV
      name <- ident
      e <- (Just <$> (symbol "=" *> expression)) <|> pure Nothing
      symbol ";"
      pure (AssignStmt (Just t) name e)
  )
    <|> ( do
            name <- ident
            symbol "="
            e <- expression
            symbol ";"
            pure (AssignStmt Nothing name (Just e))
        )

whileStmt :: Parser Statement
whileStmt = WhileStmt <$> (keyword "while" *> parens expression) <*> block

returnStmt :: Parser Statement
returnStmt =
  ReturnStmt
    <$> ( keyword "return"
            *> ((Just <$> expression) <|> pure Nothing)
            <* symbol ";"
        )

ifStmt :: Parser Statement
ifStmt =
  IfStmt
    <$> (keyword "if" *> (parens expression))
    <*> block
    <*> elseBranch
  where
    elseBranch = Just <$> (keyword "else" *> block) <|> (pure Nothing)

subscriptAssignStmt :: Parser Statement
subscriptAssignStmt = do
  SubscriptExp ptr idx <- expression
  symbol "="
  val <- expression
  symbol ";"
  pure (SubscriptAssignStmt ptr idx val)

callStmt :: Parser Statement
callStmt = do
  CallExp call <- expression
  symbol ";"
  pure (CallStmt call)