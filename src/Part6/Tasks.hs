{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE TypeFamilies #-}

module Part6.Tasks where

import Data.Map
import qualified Data.Map as M
import Util (notImplementedYet)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix
    { sparseMatrixWidth :: Int
    , sparseMatrixHeight :: Int
    , sparseMatrixElements :: Map (Int, Int) a
    }
    deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже

-- NOTE: По-хорошему нужно вынести все операции в класс и для части из них указать
-- стандартную реализацию, сохраняя возможность определить эффективный вариант в
-- самом классе, но мне лень
class (Num (Element mx)) => Matrix mx where
    type Element mx

    dim :: mx -> (Int, Int)

    fromFn :: Int -> Int -> (Int -> Int -> Element mx) -> mx

    at :: mx -> (Int, Int) -> Element mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше

-- На самом деле нужен врапер вида
-- instance Num a => Matrix (Single a)
instance Matrix Int where
    type Element Int = Int

    dim _ = (1, 1)

    fromFn _ _ f = f 1 1

    at x _ = x

instance (Num a) => Matrix [[a]] where
    type Element [[a]] = a

    dim [] = (0, 0)
    dim m@(x : xs) = (length m, length xs)

    fromFn n m f = [[f i j | j <- [0 .. m - 1]] | i <- [0 .. n - 1]]

    at m (i, j) = m !! i !! j

instance (Eq a, Num a) => Matrix (SparseMatrix a) where
    type Element (SparseMatrix a) = a

    dim m = (sparseMatrixHeight m, sparseMatrixWidth m)

    fromFn n m f = SparseMatrix m n $ M.fromList [((i, j), f i j) | i <- [0 .. n - 1], j <- [0 .. m - 1], f i j /= 0]

    at m i = sparseMatrixElements m M.! i

-- Реализуйте следующие функции
-- Единичная матрица
eye :: (Matrix m) => Int -> m
eye w = fromFn w w (\i j -> if i == j then 1 else 0)

-- Матрица, заполненная нулями
zero :: (Matrix m) => Int -> Int -> m
zero w h = fromFn h w (\_ _ -> 0)

-- Перемножение матриц
multiplyMatrix :: (Matrix m) => m -> m -> m
multiplyMatrix a b =
    if ma /= nb
        then error "multiplyMatrix: inner dimensions don't match"
        else fromFn na mb $ \i j ->
            sum [at a (i, k) * at b (k, j) | k <- [0 .. ma - 1]]
  where
    (na, ma) = dim a
    (nb, mb) = dim b

-- Определитель матрицы
determinant :: (Matrix m) => m -> Element m
determinant mat =
    if
        | n /= m -> error "determinant: matrix not square"
        | n == 0 -> 1
        | n == 1 -> at mat (0, 0)
        | otherwise ->
            sum
                [ (if even j then 1 else -1)
                    * at mat (0, j)
                    * determinant (minor mat (0, j))
                | j <- [0 .. n - 1]
                ]
  where
    (n, m) = dim mat

    minor :: (Matrix mx) => mx -> (Int, Int) -> mx
    minor mat (ri, rj) = fromFn (n - 1) (m - 1) $ \i j ->
        at mat (if i < ri then i else i + 1, if j < rj then j else j + 1)
      where
        (n, m) = dim mat
