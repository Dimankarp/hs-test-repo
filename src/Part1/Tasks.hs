module Part1.Tasks where

import Util (notImplementedYet)

factorial :: Integer -> Integer
factorial 0 = 1
factorial 1 = 1
factorial n = n * factorial (n - 1)

reduceArg :: Double -> Double
reduceArg x = x - fromIntegral (truncate (x / twopi)) * twopi
  where
    twopi = 2 * pi

trigSum x off = sum $ map (\i -> (-1.0) ^^ i * arg ^ (2 * i + off) / fromIntegral (factorial (2 * i + off))) [0 .. n]
  where
    arg = reduceArg x
    n = 50

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = trigSum x 1

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = trigSum x 0

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD x y =
  let helper x y
        | x == 0 = y
        | y == 0 = x
        | x <= y = helper x $ rem y x
        | y < x = helper y $ rem x y
   in helper (abs x) (abs y)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?

isLeap y
  | mod y 400 == 0 = True
  | mod y 100 == 0 = False
  | mod y 4 == 0 = True
  | otherwise = False

monthDays m isLeap = 30 + (mod (m + div m 8) 2) - off
  where
    off
      | m == 2 && isLeap = 1
      | m == 2 = 2
      | otherwise = 0

isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect d m y = (m > 0 && m <= 12) && (d > 0 && d <= monthDays m leap) && (y >= 0)
  where
    leap = isLeap y

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x 0 = 1
myPow x 1 = x
myPow x y = x * myPow x (y - 1)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime x =
  let helper x 1 = True
      helper x y = not (mod x y == 0) && helper x (y - 1)
   in helper x $ floor $ sqrt $ fromInteger x

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea points = 0.5 * abs s
  where
    s = foldl' (\s ((x1, y1), (x2, y2)) -> s + x1 * y2 - x2 * y1) 0 $ zip points $ drop 1 $ points ++ (take 1 points)

listMax (h : t) = foldl max h t

listMin (h : t) = foldl min h t

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c =
  let big = listMax [a, b, c]
      sm = listMin [a, b, c]
      mid = a + b + c - big - sm
      helper b m s
        | b > s + m = -1
        | otherwise =
            let cos = (m ^ 2 + s ^ 2 - b ^ 2) / (2 * m * s)
                delta = 0.00001
                res
                  | abs cos <= delta = 2
                  | cos > 0 = 1
                  | otherwise = 0
             in res
   in helper big mid sm
