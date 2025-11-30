module Matrix (
    Matrix(..),
    fromList,
    toList,
    scale,
    (><),
    (<+>),
    (<->),
    (<=>),
    (<||>),
    trans,
    showMatrix,
    showMatrixDense,
    readMatrix,
    (<!>),
    rowMatrix,
    colMatrix,
    rowMatrices,
    colMatrices,
) where

import Control.Monad
import Data.Array
import Data.List

data Matrix a = Matrix
    { nrows :: Int
    , ncols :: Int
    , arr :: Array (Int, Int) a
    }
    deriving (Eq)

instance (Ord a) => Ord (Matrix a) where
    compare (Matrix r c a) (Matrix r' c' a')
        | r == r' && c == c' = compare (elems a) (elems a')
        | otherwise = error "lexigraphical incomparable"

fromList :: Int -> Int -> [[a]] -> Matrix a
fromList r c xss
    | r <= 0 || c <= 0 = error "dim must be positive"
    | length xss /= r = error "row number mismatch"
    | any (\row -> length row /= c) xss = error "col number mismatch"
    | otherwise = Matrix r c arr'
  where
    bounds' = ((1, 1), (r, c))
    idxs = [(i, j) | i <- [1 .. r], j <- [1 .. c]]
    nums = concat xss
    arr' = array bounds' $ zip idxs nums

toList :: Matrix a -> [[a]]
toList (Matrix r c a) = [[a ! (i, j) | j <- [1 .. c]] | i <- [1 .. r]]

(<!>) :: Matrix a -> (Int, Int) -> a
(Matrix r c a) <!> (i, j)
    | 1 <= i && i <= r && 1 <= j && j <= c = a ! (i, j)
    | otherwise = error "index out of bound"

instance Functor Matrix where
    fmap f (Matrix r c a) = Matrix r c (fmap f a)

scale :: (Num a) => a -> Matrix a -> Matrix a
scale k = fmap (k *)

(><) :: (Num a) => Matrix a -> Matrix a -> Matrix a
(Matrix m n a) >< (Matrix n' p b)
    | n /= n' = error $ "dims mismatch" ++ show m ++ "x" ++ show n ++ " >< " ++ show n' ++ "x" ++ show p
    | otherwise = Matrix m p $ array ((1, 1), (m, p)) c
  where
    ec (i, j) = sum [(a ! (i, k)) * (b ! (k, j)) | k <- [1 .. n]]
    c = [((i, j), ec (i, j)) | i <- [1 .. m], j <- [1 .. p]]

trans :: Matrix a -> Matrix a
trans (Matrix r c a) = Matrix c r $ array ((1, 1), (c, r)) t
  where
    t = [((j, i), a ! (i, j)) | i <- [1 .. r], j <- [1 .. c]]

showMatrix :: (Show a) => Matrix a -> String -> String -> String
showMatrix (Matrix r c a) sepr sepl = intercalate sepl lines'
  where
    rows = [[show $ a ! (i, j) | j <- [1 .. c]] | i <- [1 .. r]]
    lines' = map (intercalate sepr) rows

showMatrixDense :: (Show a) => Matrix a -> String
showMatrixDense m = showMatrix m "" ""

readMatrix :: (Read a) => Int -> Int -> IO (Matrix a)
readMatrix r c
    | r <= 0 || c <= 0 = error "invalid dim"
    | otherwise = do
        lines' <- replicateM r getLine
        return $ fromList r c $ map parseRow lines'
  where
    parseRow ln
        | length tokens /= c = error "column mismatch"
        | otherwise = map read tokens
      where
        tokens = words ln

(<+>) :: (Num a) => Matrix a -> Matrix a -> Matrix a
(Matrix r c a) <+> (Matrix r' c' b)
    | r /= r' || c /= c' = error "dim mismatch"
    | otherwise = Matrix r c $ listArray (bounds a) $ zipWith (+) (elems a) (elems b)

(<->) :: (Num a) => Matrix a -> Matrix a -> Matrix a
x <-> y = x <+> fmap negate y

(<=>) :: Matrix a -> Matrix a -> Matrix a
(Matrix r1 c a) <=> (Matrix r2 c' b)
    | c /= c' = error "dim mismatch"
    | otherwise = Matrix (r1 + r2) c $ listArray ((1, 1), (r1 + r2, c)) $ elems a ++ elems b

(<||>) :: Matrix a -> Matrix a -> Matrix a
a <||> b = trans $ trans a <=> trans b

rowMatrix :: Int -> Matrix a -> Matrix a
rowMatrix i (Matrix r c a)
    | 1 <= i && i <= r = Matrix 1 c $ ixmap ((1, 1), (1, c)) (\(1, j) -> (i, j)) a
    | otherwise = error "invalid index"

colMatrix :: Int -> Matrix a -> Matrix a
colMatrix j m = trans $ rowMatrix j $ trans m

rowMatrices :: Matrix a -> [Matrix a]
rowMatrices m = [rowMatrix i m | i <- [1 .. nrows m]]

colMatrices :: Matrix a -> [Matrix a]
colMatrices m = [colMatrix i m | i <- [1 .. ncols m]]
