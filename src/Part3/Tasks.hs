{-# LANGUAGE ViewPatterns #-}
module Part3.Tasks where

import Util (notImplementedYet)

import Data.Function (on)
import Data.List (group, sort, maximumBy, partition)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = map f [n..]

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
-- ff = iterate
-- ^ как я понял, имеется в виду самому реализовать?
ff f x = x : ff f (f x)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq = head . maximumBy (compare `on` length) . group . sort . concat . map go
  where
    go ((`quotRem` 10) -> (q, r))
      | q == 0 = [r]
      | otherwise = r : go q

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq [] = []
uniq (x:xs)
  | elem x xs = uniq xs
  | otherwise = x : uniq xs

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy _ [] = []
grokBy f (x:xs) = (k, x:eqs) : grokBy f notEqs
  where
    k = f x
    (eqs, notEqs) = partition (\y -> f y == k) xs
