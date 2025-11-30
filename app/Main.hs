module Main where
import Matrix
import Binary
import BinaryMatrix
import Data.List
import qualified Data.Map.Strict as Map
import Data.Ord
import Control.Monad
import Data.Maybe

main :: IO ()
main = program5

readMN :: IO (Int, Int)
readMN = do
  l <- getLine
  let [m, n] = map read $ words l
  return (m, n)

readCodes :: Int -> IO [BinaryMatrix]
readCodes n = do
  ks <- getLine
  let k = read ks :: Int
  cs <- replicateM k getLine

  return $ map parseLine cs
  where parseLine ln = fromList 1 n [map (\c -> read [c] ::Binary) ln]

createEncodeParityMatrix :: Int -> Int -> IO (BinaryMatrix, BinaryMatrix)
createEncodeParityMatrix m n = do
  let r = n - m
  h <- readMatrix m r :: IO BinaryMatrix

  let e = identityBinaryMatrix m <||> h
  let f = h <=> identityBinaryMatrix r
  return (e, f)

groupByF :: (BinaryMatrix -> BinaryMatrix) -> [BinaryMatrix] -> Map.Map BinaryMatrix [BinaryMatrix]
groupByF fh xs = Map.map reverse $ foldl' (\m x -> Map.insertWith (++) (fh x) [x] m) Map.empty xs

compareWithNorm :: BinaryMatrix -> BinaryMatrix -> Ordering
compareWithNorm = comparing norm <> comparing id

cosetHead :: [BinaryMatrix] -> BinaryMatrix
cosetHead = minimumBy compareWithNorm

coset :: BinaryMatrix -> [BinaryMatrix] -> [BinaryMatrix]
coset x = map (<+> x)

sortedCosetHeads :: Int -> Int -> (BinaryMatrix->BinaryMatrix) -> (BinaryMatrix -> BinaryMatrix) -> [BinaryMatrix]
sortedCosetHeads _ n _ fh = sortBy compareWithNorm heads
  where
    bns = rowMatrices $ genBinaryMatrix n
    heads = map cosetHead $ Map.elems $ groupByF fh bns

decode :: BinaryMatrix -> [BinaryMatrix] -> (BinaryMatrix -> BinaryMatrix) -> (BinaryMatrix -> BinaryMatrix) -> (BinaryMatrix, BinaryMatrix, BinaryMatrix)
decode c heads fh inv = (f, e, d)
  where
    f = fh c
    e = fromJust $ find (\x -> fh x == f) heads
    d = inv (c <+> e)

third :: (a, b, c) -> c
third (_,_,t) = t

program1 :: IO()
program1 = do
  (m, n) <- readMN
  (e, f) <- createEncodeParityMatrix m n
  let eh = (>< e)

  let bs = rowMatrices $ genBinaryMatrix m
  let ss = map (\b -> "e(" ++ showMatrixDense b ++ ")=" ++ showMatrixDense (eh b)) bs

  putStrLn $ intercalate "\n" ss

  return ()

program2 :: IO()
program2 = do
  (m, n) <- readMN
  (e, f) <- createEncodeParityMatrix m n
  let eh = (>< e)
  let fh = (>< f)

  let im = map eh $ rowMatrices $ genBinaryMatrix m

  let sortedCosets = map (`coset` im) $ sortedCosetHeads m n eh fh

  let ss = intercalate "\n" $ map (unwords . map showMatrixDense) sortedCosets

  putStrLn ss

  return ()

program3 :: IO()
program3 = do
  (m, n) <- readMN
  (e, f) <- createEncodeParityMatrix m n
  let eh = (>< e)
  let fh = (>< f)
  let invE = identityBinaryMatrix m <=> zeroBinaryMatrix (n - m) m

  cs <- readCodes n

  let heads = sortedCosetHeads m n eh fh

  let dec c = third (decode c heads fh (>< invE))

  let ss = map (\c -> "d("++ showMatrixDense c ++ ")=" ++ showMatrixDense (dec c) ) cs

  putStrLn $ intercalate "\n" ss

  return ()

program4 :: IO()
program4 = do
  (m, n) <- readMN
  (e, f) <- createEncodeParityMatrix m n
  let eh = (>< e)
  let fh = (>< f)

  let heads = sortedCosetHeads m n eh fh

  let ss = map (\h -> showMatrixDense h ++ " " ++ showMatrixDense (fh h) ) heads

  putStrLn $ intercalate "\n" ss

  return ()

formatOutput5 :: BinaryMatrix -> (BinaryMatrix, BinaryMatrix, BinaryMatrix) -> String
formatOutput5 c (syn, err, dec) = "f(" ++ xstr ++ ")=" ++ fstr ++ " e=" ++ estr ++ " d(" ++ xstr ++ ")=" ++ dstr
  where
    xstr = showMatrixDense c
    fstr = showMatrixDense syn
    estr = showMatrixDense err
    dstr = showMatrixDense dec

program5 :: IO()
program5 = do
  (m, n) <- readMN
  (e, f) <- createEncodeParityMatrix m n
  let eh = (>< e)
  let fh = (>< f)
  let invE = identityBinaryMatrix m <=> zeroBinaryMatrix (n - m) m

  cs <- readCodes n

  let heads = sortedCosetHeads m n eh fh

  let ss = map (\c -> formatOutput5 c $ decode c heads fh (>< invE)) cs

  putStrLn $ intercalate "\n" ss
  return ()
