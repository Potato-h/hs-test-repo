module Part5.Tasks where

import Util (notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl _ b [] = b
myFoldl f b (x : xs) = myFoldl f (f b x) xs

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr _ b [] = b
myFoldr f b (x : xs) = f x (myFoldr f b xs)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f = myFoldr (\x b -> f x : b) []

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f = myFoldr (\x acc -> f x <> acc) []

myConcat :: [[a]] -> [a]
myConcat = myConcatMap id

myReverse :: [a] -> [a]
myReverse = myFoldl (flip (:)) []

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = myFoldr (\x b -> if p x then x : b else b) []

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p = myFoldr step ([], [])
  where
    step x (l, r) = if p x then (x : l, r) else (l, x : r)
