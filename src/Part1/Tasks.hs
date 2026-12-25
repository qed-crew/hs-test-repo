{-# LANGUAGE ViewPatterns #-}
module Part1.Tasks where

import Data.Fixed (mod')

import Util(notImplementedYet)

fact :: Int -> Integer
fact x = if x <= 1 then 1 else (toInteger x) * fact (x - 1)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = sum $ take 100 $ map mem [0..]
  where
    wx = x `mod'` (2 * pi) 
    sgn n = if odd n then -1 else 1
    mem n = (sgn n) * (wx ^ (2 * n + 1)) / (fromIntegral $ fact $ 2 * n + 1)

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = sum $ take 100 $ map mem [0..]
  where
    wx = x `mod'` (2 * pi) 
    sgn n = if odd n then -1 else 1
    mem n = (sgn n) * (wx ^ (2 * n)) / (fromIntegral $ fact $ 2 * n)

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD (abs -> a) (abs -> b)
  | b == 0 = a
  | a < b = myGCD b a
  | otherwise = myGCD b (a `mod` b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect d m y
  | d <= 0 || d > 31 || m <= 0 || m > 12 || y <= 0 = False
  | allows30 && d == 31 = False
  | m == 2 && d > (if leap then 29 else 28) = False
  | otherwise = True
  where
    allows30 = elem m [4, 6, 9, 11]
    leap = (y `mod` 4 == 0 && y `mod` 100 /= 0) || (y `mod` 400 == 0)
   

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow a 0 = 1
myPow a b = a * myPow a (b - 1)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime x = x /= 1 && all (\y -> x `mod` y /= 0) [2..(x-1)]
-- ^ слабые тесты, если убрать `x /= 1 &&`, то тоже проходит

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea points = abs (sum ps) / 2
  where
    ps = zipWith (\(x1, y1) (x2, y2) -> x1 * y2 - x2 * y1) points (drop 1 points ++ take 1 points) 

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | not isTriangle = -1
  | c2 > ss = 0
  | c2 == ss = 2
  | otherwise = 1
  where
    isTriangle = a + b > c && b + c > a && a + c > b
    xs = [a, b, c]
    c2 = (max a (max b c)) ^ 2
    ss = (sum $ map (^ 2) xs) - c2


