{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Util (notImplementedYet)
import Data.Map
import qualified Data.Map.Strict as Map

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
  build :: (Int -> Int -> Int) -> Int -> Int -> mx
  width :: mx -> Int
  height :: mx -> Int
  at :: Int -> Int -> mx -> Int

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  build f 1 1 = f 0 0
  build f _ _ = error "(Matrix Int) is a 1x1 matrix only"

  width m = 1

  height m = 1

  at x y m
    | x /= 0    = error "x is out of bounds"
    | y /= 0    = error "y is out of bounds"
    | otherwise = m

instance Matrix [[Int]] where
  build f w h
    | w <= 0    = error "width must be positive"
    | h <= 0    = error "height must be positive"
    | otherwise = [[f x y | x <- [0..w-1]] | y <- [0..h-1]]

  width []    = 0
  width (h:_) = length h

  height m = length m

  at x y m
    | x < 0 || x >= width m  = error "x is out of bounds"
    | y < 0 || y >= height m = error "y is out of bounds"
    | otherwise = m!!y!!x

instance Matrix (SparseMatrix Int) where
  build f w h
    | w <= 0    = error "width must be positive"
    | h <= 0    = error "height must be positive"
    | otherwise = SparseMatrix {
        sparseMatrixWidth    = w,
        sparseMatrixHeight   = h,
        sparseMatrixElements = Map.fromList [
            ((x, y), v) |
              y <- [0..h-1],
              x <- [0..w-1],
              let v = f x y,
              v /= 0
          ]
      }
  width SparseMatrix {sparseMatrixWidth = w} = w

  height SparseMatrix {sparseMatrixHeight = h} = h

  at x y m
    | x < 0 || x >= width m  = error "x is out of bounds"
    | y < 0 || y >= height m = error "y is out of bounds"
    | otherwise = Map.findWithDefault 0 (x, y) elems
      where
        elems = sparseMatrixElements m

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = build (\x y -> if x == y then 1 else 0) w w

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = build (\_ _ -> 0) w h

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix ma mb = build f newWidth newHeight
  where
    newHeight = height ma 
    newWidth  = width mb
    maxEdge   = max newHeight newWidth
    f x y     = sum $ fmap (\q -> (at x q ma) * (at q y mb)) [0..maxEdge-1]


minorBuilderHelper :: Int -> (Int -> Int)
minorBuilderHelper coordToRemove coord = if coord >= coordToRemove then coord + 1 else coord

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant m
  | w /= h    = error "determinant is not defined for non-square matrices"
  | n == 0    = 1
  | otherwise = sum [(-1)^x * at x 0 m * determinant (minor x 0 `asTypeOf` m) | x <- [0..n-1]]
  where
    w = width m
    h = height m
    n = w

    minorMatrixN = n - 1
    minor x' y' = build f minorMatrixN minorMatrixN
      where
        f x'' y'' = at (minorBuilderHelper x' x'') (minorBuilderHelper y' y'') m
