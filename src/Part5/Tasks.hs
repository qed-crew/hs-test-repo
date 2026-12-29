module Part5.Tasks where

import Util(notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f = go
  where
    go acc [] = acc
    go acc (x:xs) = go (f acc x) xs

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f z = go
  where
    go [] = z
    go (x:xs) = f x (go xs)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f = myFoldr (\a lst -> (f a) : lst) []

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f = myFoldr (\a lst -> f a <> lst) []

myConcat :: [[a]] -> [a]
myConcat = myConcatMap id -- myFoldr (<>) []

myReverse :: [a] -> [a]
myReverse = myFoldl (flip (:)) []

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = myFoldr (\a lst -> if p a then a : lst else lst) []

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p = myFoldr decide ([], [])
  where
    decide x (pos, neg) = if p x then (x:pos, neg) else (pos, x:neg)

