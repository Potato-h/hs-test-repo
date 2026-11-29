module Part3.Tasks where

import Data.Char (digitToInt)
import Data.Function (on, (&))
import Data.List (maximumBy, sort)
import qualified Data.List.NonEmpty as NE
import Util (notImplementedYet)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = f n : finc f (n + 1)

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f a = a : ff f (f a)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq xs =
    xs
        & concatMap show
        & NE.groupAllWith id
        & maximumBy (compare `on` NE.length)
        & \(c NE.:| _) -> digitToInt c

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq [] = []
uniq (x : xs) = x : uniq (filter (/= x) xs)

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f = foldl (\acc a -> insert acc (f a) a) []
  where
    insert [] k a = [(k, [a])]
    insert ((k', a') : xs) k a | k == k' = (k, a : a') : xs
    insert (ka : xs) k a = ka : insert xs k a
