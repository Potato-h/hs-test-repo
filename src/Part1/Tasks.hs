{-# HLINT ignore "Use <$>" #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Part1.Tasks where

import Data.List (sort)
import Util (notImplementedYet)

taylor :: (Double -> Int -> Double) -> Double -> Double
taylor step x = sum $ takeWhile (\x -> abs x > 0.0001) $ scanl step x [1 ..]

normalize :: Double -> Double
normalize x = x - (2 * pi) * fromIntegral (floor ((x + pi) / (2 * pi)) :: Integer)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = taylor step x'
  where
    x' = normalize x
    step prev n = -(prev * (x' * x') / fromIntegral (2 * n * (2 * n + 1)))

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = taylor step 1.0
  where
    x' = normalize x
    step prev n = -(prev * (x' * x') / fromIntegral ((2 * n - 1) * (2 * n)))

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD x 0 = abs x
myGCD x y = myGCD y (x `mod` y)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year = year >= 0 && between month 0 12 && between day 0 daysInMonth
  where
    between x l r = l <= x && x <= r

    isLeapYear = (year `mod` 4 == 0 && year `mod` 100 /= 0) || (year `mod` 400 == 0)

    daysInMonth
        | month == 2 = if isLeapYear then 29 else 28
        | month `elem` [4, 6, 9, 11] = 30
        | month `elem` [1, 3, 5, 7, 8, 10, 12] = 31
        | otherwise = -1

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow a 0 = 1
myPow a 1 = a
myPow a n = correction * half * half
  where
    half = myPow a (n `div` 2)
    correction = if n `mod` 2 == 1 then a else 1

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n = all (\i -> n `mod` i /= 0) $ takeWhile (\i -> i * i <= n) [2 .. n]

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea points = 0.5 * abs (sum (fmap part pairs))
  where
    pairs = zip points $ drop 1 $ cycle points
    part ((x, y), (x', y')) = x * y' - y * x'

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c =
    if x + y <= z
        then -1
        else case compare (x * x + y * y) (z * z) of
            LT -> 0
            EQ -> 2
            GT -> 1
  where
    x = min a (min b c)
    z = max a (max b c)
    y = max (min a b) (min (max a b) c)
