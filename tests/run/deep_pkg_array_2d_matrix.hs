module Main where

import Data.Array.IArray (Array, array, assocs, bounds, listArray, (!))
import Data.Array.ST (STUArray, newArray, readArray, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray)

type Mat = UArray (Int, Int) Double

matMul :: Mat -> Mat -> Mat
matMul a b =
  let ((r0, c0), (r1, c1)) = bounds a
      ((_, _), (_, k1)) = bounds b
  in array ((r0, c0), (r1, k1))
       [ ((i, j), sum [a ! (i, k) * b ! (k, j) | k <- [c0 .. c1]])
       | i <- [r0 .. r1]
       , j <- [c0 .. k1]
       ]

transposeAndScale :: Double -> Mat -> Mat
transposeAndScale factor m = runSTUArray $ do
  let ((r0, c0), (r1, c1)) = bounds m
  dst <- newArray ((c0, r0), (c1, r1)) 0.0
  mapM_ (\(i, j) -> do
    writeArray dst (j, i) (m ! (i, j) * factor))
    [(i, j) | i <- [r0 .. r1], j <- [c0 .. c1]]
  -- Mutate diagonal element via readArray + writeArray
  v00 <- readArray dst (c0, r0)
  writeArray dst (c0, r0) (v00 + 1.0)
  pure dst

-- Lazy Array DP: Levenshtein edit distance
editDistance :: String -> String -> Int
editDistance xs ys = dp ! (m, n)
  where
    m = length xs
    n = length ys
    ax = listArray (1, m) xs :: Array Int Char
    ay = listArray (1, n) ys :: Array Int Char
    dp :: Array (Int, Int) Int
    dp = array ((0, 0), (m, n)) [((i, j), cell i j) | i <- [0 .. m], j <- [0 .. n]]
    cell 0 j = j
    cell i 0 = i
    cell i j
      | ax ! i == ay ! j = dp ! (i - 1, j - 1)
      | otherwise = 1 + minimum [dp ! (i - 1, j), dp ! (i, j - 1), dp ! (i - 1, j - 1)]

main :: IO ()
main = do
  let a = listArray ((0, 0), (1, 2)) [1.0, 2.0, 3.0, 4.0, 5.0, 6.0] :: Mat
      b = listArray ((0, 0), (2, 1)) [7.0, 8.0, 9.0, 10.0, 11.0, 12.0] :: Mat
      c = matMul a b
      t = transposeAndScale 0.5 a
  print (assocs c)
  print (assocs t)
  print (editDistance "kitten" "sitting")
  print (editDistance "haskell" "pascal")
  print (editDistance "" "abc")
