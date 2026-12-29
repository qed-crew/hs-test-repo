{-# LANGUAGE ViewPatterns #-}
module Part2.Tasks where

import Util(notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
t1 |+| t2 = BinaryTerm { op = Plus, lhv = t1, rhv = t2 }
(|-|) :: Term -> Term -> Term
t1 |-| t2 = BinaryTerm { op = Minus, lhv = t1, rhv = t2 }
(|*|) :: Term -> Term -> Term
t1 |*| t2 = BinaryTerm { op = Times, lhv = t1, rhv = t2 }

-- такие же как у +, -, *
infixl 6 |+|, |-|
infixl 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement = go
  where
    go (Variable x) | x == varName = replacement
    go (BinaryTerm op t1 t2) = BinaryTerm op (go t1) (go t2)
    go x = x

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (BinaryTerm op (evaluate -> IntConstant x) (evaluate -> IntConstant y)) =
-- ^ goosedb гордился бы мной
  case op of
    Plus -> IntConstant (x + y)
    Minus -> IntConstant (x - y)
    Times -> IntConstant (x * y)
evaluate x = x
