module Part2.Tasks where

import Util (notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term
  = IntConstant {intValue :: Int} -- числовая константа
  | Variable {varName :: String} -- переменная
  | BinaryTerm {op :: BinaryOp, lhv :: Term, rhv :: Term} -- бинарная операция
  deriving (Show, Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
(|+|) a b = BinaryTerm Plus a b

infixl 5 |+|

(|-|) :: Term -> Term -> Term
(|-|) a b = BinaryTerm Minus a b

infixl 5 |-|

(|*|) :: Term -> Term -> Term
(|*|) a b = BinaryTerm Times a b

infixl 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement v@(Variable name)
  | name == varName = replacement
  | otherwise = v
replaceVar varName replacement (BinaryTerm op a b) = BinaryTerm op (repl a) $ repl b
  where
    repl = replaceVar varName replacement
replaceVar varName replacement exp = exp

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
tryEval (BinaryTerm op (IntConstant a) (IntConstant b))
  | op == Plus = (IntConstant $ a + b)
  | op == Minus = (IntConstant $ a - b)
  | op == Times = (IntConstant $ a * b)
tryEval t = t

evaluate :: Term -> Term
evaluate (BinaryTerm op a b) = tryEval $ BinaryTerm op (evaluate a) (evaluate b)
evaluate t = t
