module Part7.Tests where

import Control.Applicative (Alternative (..))
import Data.Either (isLeft, isRight)
import Part7.Ast
import Part7.Lang
import Part7.Parser
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

instance (Arbitrary a) => Arbitrary (Parser a) where
  arbitrary = Parser <$> arbitrary

equalParser :: (Eq a, Show a) => Parser a -> Parser a -> String -> Property
equalParser p1 p2 s = runParser p1 s === runParser p2 s

prop_functor ::
  Blind (Parser Int) ->
  Fun Int Int ->
  Fun Int Int ->
  String ->
  Property
prop_functor (Blind p) (Fn f) (Fn g) s =
  equalParser (fmap id p) (id p) s
    .&&. equalParser (fmap (f . g) p) (fmap f (fmap g p)) s

prop_applicative ::
  Blind (Parser Int) ->
  Fun Int Int ->
  Fun Int Int ->
  Int ->
  String ->
  Property
prop_applicative (Blind p) (Fn f) (Fn g) x s =
  equalParser (pure id <*> p) p s
    .&&. equalParser (pure (.) <*> pure f <*> pure g <*> p) (pure f <*> (pure g <*> p)) s
    .&&. equalParser (pure f <*> pure x) (pure (f x)) s
    .&&. equalParser (pure f <*> pure x) (pure ($ x) <*> pure f) s

prop_alternative ::
  Blind (Parser Int) ->
  Blind (Parser Int) ->
  Blind (Parser Int) ->
  String ->
  Property
prop_alternative (Blind p) (Blind q) (Blind r) s =
  let eq p1 p2 = either (const Nothing) Just (runParser p1 s) === either (const Nothing) Just (runParser p2 s)
   in eq (empty <|> p) p
        .&&. eq (p <|> empty) p
        .&&. eq ((p <|> q) <|> r) (p <|> (q <|> r))

prop_monad ::
  Int ->
  Blind (Parser Int) ->
  Fun Int (Blind (Parser Int)) ->
  Fun Int (Blind (Parser Int)) ->
  String ->
  Property
prop_monad x (Blind m) (Fn f) (Fn g) s =
  let f' a = let Blind p = f a in p
      g' a = let Blind p = g a in p
   in equalParser (pure x >>= f') (f' x) s
        .&&. equalParser (m >>= pure) m s
        .&&. equalParser ((m >>= f') >>= g') (m >>= (\a -> f' a >>= g')) s

prop_monadFail :: String -> String -> Property
prop_monadFail msg s =
  runParser (fail msg :: Parser Int) s === Left msg

unit_combinators :: Assertion
unit_combinators = do
  runParser eofP "" @?= Right ("", ())
  assertBool "eofP" (isLeft (runParser eofP "a"))

  runParser (charP 'a') "ab" @?= Right ("b", ())
  assertBool "charP" (isLeft (runParser (charP 'a') "b"))

  runParser anyCharP "ab" @?= Right ("b", 'a')
  assertBool "anyCharP" (isLeft (runParser anyCharP ""))

  runParser (stringP "ab") "abc" @?= Right ("c", ())
  assertBool "stringP" (isLeft (runParser (stringP "ab") "ac"))

  runParser (sepBy (charP 'a') (charP ',')) "" @?= Right ("", [])
  runParser (sepBy (charP 'a') (charP ',')) "a,a,b" @?= Right (",b", [(), ()])

  runParser (sepBy1 (charP 'a') (charP ',')) "a,a" @?= Right ("", [(), ()])
  assertBool "sepBy1" (isLeft (runParser (sepBy1 (charP 'a') (charP ',')) ""))

  runParser (Part7.Parser.optional 'z' (satisfy (== 'a'))) "a" @?= Right ("", 'a')
  runParser (Part7.Parser.optional 'z' (satisfy (== 'a'))) "b" @?= Right ("b", 'z')

  runParser (enclosed (stringP "hi") '(' ')') "(hi)x" @?= Right ("x", ())
  assertBool "enclosed" (isLeft (runParser (enclosed (stringP "hi") '(' ')') "(hi"))

  runParser (stringUntil (/= ':')) "abc:def" @?= Right (":def", "abc")
  runParser (satisfy (== 'x')) "xy" @?= Right ("y", 'x')
  assertBool "satisfy" (isLeft (runParser (satisfy (== 'x')) "y"))

  runParser spaces "  x" @?= Right ("x", "  ")
  runParser (token (charP 'a')) "a  x" @?= Right ("x", ())
  runParser (symbol "hi") "hi  x" @?= Right ("x", ())
  runParser (chainl1 intVal ((+) <$ symbol "+" <|> (-) <$ symbol "-")) "5-2-1" @?= Right ("", 2)

unit_ident :: Assertion
unit_ident = do
  runParser ident "foo_1 " @?= Right ("", "foo_1")
  assertBool "keyword" (isLeft (runParser ident "while"))

unit_intVal :: Assertion
unit_intVal = do
  runParser intVal "42 " @?= Right ("", 42)
  assertBool "non-digit" (isLeft (runParser intVal "abc"))

unit_boolVal :: Assertion
unit_boolVal = do
  runParser boolVal "true" @?= Right ("", True)
  runParser boolVal "false" @?= Right ("", False)
  assertBool "word boundary" (isLeft (runParser boolVal "truex"))

unit_litVal :: Assertion
unit_litVal = do
  runParser litVal "\"hi\"" @?= Right ("", LitStr "hi")
  runParser litVal "7" @?= Right ("", LitInt 7)
  runParser litVal "true" @?= Right ("", LitBool True)

unit_primaryExpr :: Assertion
unit_primaryExpr = do
  runParser primaryExpr "(1)" @?= Right ("", LitExp (LitInt 1))
  runParser primaryExpr "x" @?= Right ("", IdExp "x")

unit_postfixExpr :: Assertion
unit_postfixExpr = do
  runParser postfixExpr "f(1, x)[0]"
    @?= Right
      ( "",
        SubscriptExp
          (CallExp (FuncCall (IdExp "f") [LitExp (LitInt 1), IdExp "x"]))
          (LitExp (LitInt 0))
      )

unit_unaryExpr :: Assertion
unit_unaryExpr = do
  runParser unaryExpr "-x" @?= Right ("", UnarOpExp Minus (IdExp "x"))
  runParser unaryExpr "!flag" @?= Right ("", UnarOpExp Not (IdExp "flag"))

unit_expression :: Assertion
unit_expression = do
  runParser expression "1 + 2 * 3"
    @?= Right ("", BinOpExp Add (LitExp (LitInt 1)) (BinOpExp Mul (LitExp (LitInt 2)) (LitExp (LitInt 3))))
  runParser expression "a == 1 || b != 2 && c < 3"
    @?= Right
      ( "",
        BinOpExp
          Or
          (BinOpExp Eq (IdExp "a") (LitExp (LitInt 1)))
          ( BinOpExp
              And
              (BinOpExp Neq (IdExp "b") (LitExp (LitInt 2)))
              (BinOpExp Less (IdExp "c") (LitExp (LitInt 3)))
          )
      )

unit_typeV :: Assertion
unit_typeV = do
  runParser typeV "int" @?= Right ("", IntType)
  runParser typeV "bool" @?= Right ("", BoolType)
  runParser typeV "string" @?= Right ("", StringType)
  runParser typeV "(int - int)" @?= Right ("", FunctionType [IntType, IntType])

unit_funcType :: Assertion
unit_funcType = do
  runParser funcType "void - void" @?= Right ("", FunctionType [VoidType, VoidType])
  runParser funcType "int - string - bool" @?= Right ("", FunctionType [IntType, StringType, BoolType])

unit_funcParam :: Assertion
unit_funcParam =
  runParser funcParam "int n" @?= Right ("", Param IntType "n")

unit_funcDecl :: Assertion
unit_funcDecl = do
  runParser funcDecl "void main()" @?= Right ("", Decl VoidType "main" [])
  runParser funcDecl "int add(int a, int b)"
    @?= Right ("", Decl IntType "add" [Param IntType "a", Param IntType "b"])

unit_function :: Assertion
unit_function = do
  runParser Part7.Lang.function "int f();"
    @?= Right ("", Func (Decl IntType "f" []) Nothing)
  runParser Part7.Lang.function "int f(int x) { return x; }"
    @?= Right ("", Func (Decl IntType "f" [Param IntType "x"]) (Just [ReturnStmt (Just (IdExp "x"))]))

unit_block :: Assertion
unit_block = do
  runParser Part7.Lang.block "{ return 1; }" @?= Right ("", [ReturnStmt (Just (LitExp (LitInt 1)))])
  runParser Part7.Lang.block "return;" @?= Right ("", [ReturnStmt Nothing])

unit_assignStmt :: Assertion
unit_assignStmt = do
  runParser assignStmt "int x = 1;" @?= Right ("", AssignStmt (Just IntType) "x" (Just (LitExp (LitInt 1))))
  runParser assignStmt "x = 2;" @?= Right ("", AssignStmt Nothing "x" (Just (LitExp (LitInt 2))))

unit_whileStmt :: Assertion
unit_whileStmt =
  runParser whileStmt "while (x < 3) { x = x + 1; }"
    @?= Right
      ( "",
        WhileStmt
          (BinOpExp Less (IdExp "x") (LitExp (LitInt 3)))
          [AssignStmt Nothing "x" (Just (BinOpExp Add (IdExp "x") (LitExp (LitInt 1))))]
      )

unit_returnStmt :: Assertion
unit_returnStmt = do
  runParser returnStmt "return;" @?= Right ("", ReturnStmt Nothing)
  runParser returnStmt "return 5;" @?= Right ("", ReturnStmt (Just (LitExp (LitInt 5))))

unit_ifStmt :: Assertion
unit_ifStmt =
  runParser ifStmt "if (c) return 1; else return 0;"
    @?= Right
      ( "",
        IfStmt
          (IdExp "c")
          [ReturnStmt (Just (LitExp (LitInt 1)))]
          (Just [ReturnStmt (Just (LitExp (LitInt 0)))])
      )

unit_subscriptAssignStmt :: Assertion
unit_subscriptAssignStmt =
  runParser subscriptAssignStmt "a[i] = b[0];"
    @?= Right ("", SubscriptAssignStmt (IdExp "a") (IdExp "i") (SubscriptExp (IdExp "b") (LitExp (LitInt 0))))

unit_callStmt :: Assertion
unit_callStmt =
  runParser callStmt "foo(1, x);"
    @?= Right ("", CallStmt (FuncCall (IdExp "foo") [LitExp (LitInt 1), IdExp "x"]))

unit_statement :: Assertion
unit_statement =
  runParser statement "return 0;" @?= Right ("", ReturnStmt (Just (LitExp (LitInt 0))))

unit_exampleFiles :: Assertion
unit_exampleFiles = do
  factorial <- readFile "src/Part7/examples/factorial.fc"
  assertBool "factorial.fc parses" (isRight (parse factorial))

  paris <- readFile "src/Part7/examples/paris.fc"
  assertBool "paris.fc parses" (isRight (parse paris))
