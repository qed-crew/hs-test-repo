{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Util (notImplementedYet)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (listToMaybe)
import qualified Data.List as L

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

type Position = (Int, Int)
type Value = Int
-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
  shape :: mx -> Position
  zeroMatrix :: Position -> mx
  updateMatrix :: mx -> Position -> Value -> mx
  getAtMatrix :: mx -> Position -> Value

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  shape _ = (1, 1)
  zeroMatrix _ = 0
  updateMatrix _ _ x = x
  getAtMatrix x _ = x

instance Matrix [[Int]] where
  shape xs = (length xs, maybe 0 length $ listToMaybe xs)
  zeroMatrix (x, y) = replicate x (replicate y 0)
  updateMatrix m (x, y) v = zipWith (\i -> zipWith (\j el -> if (i, j) == (x, y) then v else el) [0..]) [0..] m
  getAtMatrix m (x, y) = (m !! x) !! y

instance Matrix (SparseMatrix Int) where
  shape x = (sparseMatrixHeight x, sparseMatrixWidth x)
  zeroMatrix (x, y) = SparseMatrix { sparseMatrixHeight = x, sparseMatrixWidth = y, sparseMatrixElements = mempty }
  updateMatrix m pos v = m { sparseMatrixElements = M.insert pos v (sparseMatrixElements m) }
  getAtMatrix m pos = M.findWithDefault 0 pos (sparseMatrixElements m)

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = foldr (\i m -> updateMatrix m (i, i) 1) (zeroMatrix (w, w)) [0..w-1]

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = zeroMatrix (h, w)

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix a b
  | wa /= hb = error "Cannot multiple matrices due to different dimensions"
  | otherwise = foldr up (zeroMatrix (ha, wb)) [(x, y) | x <- [0..ha-1], y <- [0..wb-1]]
  where
    (ha, wa) = shape a
    (hb, wb) = shape b
    up (i, j) m = updateMatrix m (i, j) (crossProd i j)
    crossProd i j = sum $ map (\k -> getAtMatrix a (i, k) * getAtMatrix b (k, j)) [0..wa-1]
-- ^ а тесты где?

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant m
  | h /= w = error "Cannot calculate determinant for non-square matrix"
  | otherwise = sum $ map (\p -> sign p * prodAtP p) (L.permutations [0..h-1])
  where
    (h, w) = shape m
    sign p = if even (inversions p) then 1 else -1
    inversions p = length $ filter (uncurry (>)) [(x, y) | (x:xs) <- L.tails p, y <- xs]
    prodAtP p = product [getAtMatrix m (i, j) | (i, j) <- zip [0..] p]
