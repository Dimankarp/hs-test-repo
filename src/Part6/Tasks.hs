{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}
module Part6.Tasks where

import Util (notImplementedYet)
import Data.Map hiding (foldr)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
       zeros :: Int -> Int -> mx
       rows :: mx -> Int
       cols :: mx -> Int
       get  :: mx -> Int -> Int -> Int
       set  :: mx -> Int -> Int -> Int -> mx 


-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  zeros 1 1 = 0
  rows mx = 1
  cols mx = 1
  get mx 0 0 = mx 
  set mx 0 0 v = v



instance Matrix [[Int]] where

  zeros rows cols = [ [0 | _ <- [1..cols]] | _ <- [1..rows]] 
  rows mx = length mx
  cols mx = length $ head mx
  get mx r c = (mx !! r) !! c
  set mx r c v =  pref ++ [new_el] ++ (tail suff)
       where  (pref, suff) = Prelude.splitAt r mx
              el = head suff
              rest = tail suff
              (el_pref, el_suff) = Prelude.splitAt c el
              new_el = el_pref ++ [v] ++ (tail el_suff)

instance Matrix (SparseMatrix Int) where

  zeros rows cols = SparseMatrix {sparseMatrixWidth = cols, sparseMatrixHeight = rows, sparseMatrixElements = empty}
  rows mx = sparseMatrixHeight mx
  cols mx = sparseMatrixWidth mx
  get mx r c = case Data.Map.lookup (r, c) $ sparseMatrixElements mx of
       Nothing -> 0
       Just v -> v
  set mx r c v = mx {sparseMatrixElements = Data.Map.insert (r, c) v (sparseMatrixElements mx)}

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = foldr (\c mx -> set mx c c 1) (zeros w w) [0..(w-1)]
-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero cols rows = zeros rows cols
-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix m1 m2 = foldr (\(r, c, v) mx -> set mx r c v) (zeros rs cs) vals
       where dim = cols m1
             cs = cols m2
             rs = rows m1
             vals = [ (r, c, sum [(get m1 r i) * (get m2 i c) | i <- [0..dim-1]]) | r <- [0..rs-1], c <- [0..cs-1]  ]

-- Определитель матрицы

swapRows mx r1 r2 = foldr (\c mx -> set (set mx r1 c $ get mx r2 c) r2 c $ get mx r1 c) mx [0..cs-1]
    where cs = cols mx

mapRow mx r f = foldr (\c mx -> set mx r c $ f $ get mx r c ) mx [0..cs-1]
    where cs = cols mx

mapWithOtherRow mx r1 r2 f = foldr (\c mx -> set mx r1 c $ f $ (get mx r1 c, get mx r2 c)) mx [0..cs-1]
    where cs = cols mx

ensureNonZero mx k sign
  | get mx k k /= 0 = Just (mx, sign)
  | otherwise = case [r | r <- [k+1 .. rows mx - 1], get mx r k /= 0] of
      []    -> Nothing
      (r:_) -> Just (swapRows mx k r, -sign)

determHelper mx k last_pivot sign
  | k == cols mx - 1 = get mx k k * sign
  | otherwise = case ensureNonZero mx k sign of
      Nothing -> 0
      Just (mx', sign') -> determHelper newMx (k + 1) pivot sign'
        where
          pivot = get mx' k k
          newMx = foldr updateRow mx' [k+1 .. rows mx' - 1]
          updateRow r acc =
            let rk = get acc r k
            in mapWithOtherRow acc r k (\(v1, v2) -> (v1 * pivot - v2 * rk) `div` last_pivot)

determinant :: Matrix m => m -> Int
determinant mx 
  | rows mx == cols mx = determHelper mx 0 1 1
  | otherwise = error "determinant is only defined for square matrices"