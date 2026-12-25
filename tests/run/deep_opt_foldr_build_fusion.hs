module Main where

import Data.List (foldl', scanl')

primes :: [Int]
primes = sieve [2 ..]
  where
    sieve []       = []
    sieve (p : xs) = p : sieve [x | x <- xs, x `mod` p /= 0]

collatzLen :: Int -> Int
collatzLen = go 0
  where
    go acc 1 = acc
    go acc n
      | even n    = go (acc + 1) (n `div` 2)
      | otherwise = go (acc + 1) (3 * n + 1)

main :: IO ()
main = do
  let pipeline =
        foldl' (+) 0
          . map (\x -> x * 3 + 1)
          . filter (\x -> x `mod` 7 /= 0)
          . concatMap (\i -> [i, i + 1, i * 2])
          $ [1 .. 400 :: Int]
  print pipeline

  let zipped =
        zipWith (\a b -> a * 2 - b)
          (take 30 (dropWhile (< 20) primes))
          (take 30 (scanl' (+) 0 [1 ..]))
  print (sum zipped, take 8 zipped)

  let cLens = takeWhile (< 50) (map collatzLen [1 .. 25])
  print (length cLens, cLens)

  let bigSum = foldl' (\acc x -> acc + x) (0 :: Int) [x * x | x <- [1 .. 500], odd x]
  print bigSum
