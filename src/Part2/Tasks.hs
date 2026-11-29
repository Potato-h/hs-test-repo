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
infixl 6 |+|
(|+|) :: Term -> Term -> Term
(|+|) = BinaryTerm Plus

infixl 6 |-|
(|-|) :: Term -> Term -> Term
(|-|) = BinaryTerm Minus

infixl 7 |*|
(|*|) :: Term -> Term -> Term
(|*|) = BinaryTerm Times

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement expression = case expression of
    Variable v | v == varName -> replacement
    BinaryTerm op l r -> BinaryTerm op (replaceVar varName replacement l) (replaceVar varName replacement r)
    _ -> expression

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (BinaryTerm op l r) = case (evaluate l, evaluate r) of
    (IntConstant x, IntConstant y) -> IntConstant $ evalOp op x y
    (l', r') -> BinaryTerm op l' r'
  where
    evalOp :: BinaryOp -> Int -> Int -> Int
    evalOp Plus = (+)
    evalOp Minus = (-)
    evalOp Times = (*)
evaluate x = x
