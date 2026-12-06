module Part6.Tests where

import qualified Data.Map

import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Part6.Tasks

unit_eye = do
    eye 1 @?= one
    eye 1 @?= [[one]]
    eye 1 @?= SparseMatrix 1 1 (Data.Map.fromList [((0, 0), one)])
    eye 2 @?= [[one, 0], [0, one]]
    eye 2 @?= SparseMatrix 2 2 (Data.Map.fromList [((0, 0), one), ((1, 1), one)])

    where one :: Int; one = 1

unit_zero = do
    zero 1 1 @?= zz
    zero 2 1 @?= [[zz, zz]]
    zero 2 2 @?= [[zz, zz], [zz, zz]]
    zero 5 5 @?= SparseMatrix 5 5 (Data.Map.fromList ([]::[((Int, Int), Int)]))
    where zz :: Int; zz = 0

unit_multiplyMatrix = do
    multiplyMatrix (2 :: Int) 3 @?= 6
    multiplyMatrix (0 :: Int) 5 @?= 0

    multiplyMatrix ([[1, 2], [3, 4]] :: [[Int]]) [[5, 6], [7, 8]]
        @?= [[19, 22], [43, 50]]
    multiplyMatrix ([[1, 2, 3], [4, 5, 6]] :: [[Int]]) [[7, 8], [9, 10], [11, 12]]
        @?= [[58, 64], [139, 154]]
    multiplyMatrix ([[1, 2], [3, 4]] :: [[Int]]) (eye 2)
        @?= [[1, 2], [3, 4]]
    multiplyMatrix ([[1, 2], [3, 4]] :: [[Int]]) (zero 2 2)
        @?= [[0, 0], [0, 0]]

    let sm1 = SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 1 :: Int), ((0, 1), 2), ((1, 0), 3), ((1, 1), 4)])
        sm2 = SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 5 :: Int), ((0, 1), 6), ((1, 0), 7), ((1, 1), 8)])
        res = multiplyMatrix sm1 sm2
    rows res @?= 2
    cols res @?= 2
    get res 0 0 @?= 19
    get res 0 1 @?= 22
    get res 1 0 @?= 43
    get res 1 1 @?= 50

unit_determinant = do
    determinant (5 :: Int) @?= 5
    determinant (0 :: Int) @?= 0
    determinant (-3 :: Int) @?= -3

    determinant ([[7]] :: [[Int]]) @?= 7
    determinant ([[1, 2], [3, 4]] :: [[Int]]) @?= -2
    determinant ([[6, 1, 1], [4, -2, 5], [2, 8, 7]] :: [[Int]]) @?= -306
    determinant (eye 3 :: [[Int]]) @?= 1
    determinant (zero 3 3 :: [[Int]]) @?= 0

    determinant (SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 1 :: Int), ((0, 1), 2), ((1, 0), 3), ((1, 1), 4)])) @?= -2
    determinant (SparseMatrix 3 3 (Data.Map.fromList [((0, 0), 2 :: Int), ((1, 1), 3), ((2, 2), 4)])) @?= 24
    determinant (zero 3 3 :: SparseMatrix Int) @?= 0


