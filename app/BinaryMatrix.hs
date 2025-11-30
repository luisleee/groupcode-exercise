module BinaryMatrix (
    BinaryMatrix,
    norm,
    distance,
    genBinaryMatrix,
    identityBinaryMatrix,
    zeroBinaryMatrix,
    compareWithNorm,
) where

import Binary
import Control.Monad
import Data.Array
import Data.Ord
import Matrix

type BinaryMatrix = Matrix Binary

norm :: BinaryMatrix -> Int
norm m = sum [1 | i <- [1 .. nrows m], j <- [1 .. ncols m], m <!> (i, j) == Binary True]

distance :: BinaryMatrix -> BinaryMatrix -> Int
distance x y = norm $ x <-> y

genBinaryList :: Int -> [[Binary]]
genBinaryList n
    | n < 0 = error "invalid length"
    | otherwise = replicateM n [0, 1]

genBinaryMatrix :: Int -> BinaryMatrix
genBinaryMatrix n = fromList (2 ^ n) n $ genBinaryList n

identityBinaryMatrix :: Int -> BinaryMatrix
identityBinaryMatrix n
    | n <= 0 = error "invalid dim"
    | otherwise = Matrix n n $ array ((1, 1), (n, n)) $ [((i, j), Binary (i == j)) | i <- [1 .. n], j <- [1 .. n]]

zeroBinaryMatrix :: Int -> Int -> BinaryMatrix
zeroBinaryMatrix n m
    | n <= 0 || m <= 0 = error "invalid dim"
    | otherwise = Matrix n m $ array ((1, 1), (n, m)) $ [((i, j), Binary False) | i <- [1 .. n], j <- [1 .. m]]

compareWithNorm :: BinaryMatrix -> BinaryMatrix -> Ordering
compareWithNorm = comparing norm <> comparing id
