-- A constant floated out of a function (full laziness: `myCycle "ab"` in `pick`) is freed once
-- no code that can still run uses it, as GHC frees it. Here it grows to millions of cells while
-- `pick` walks it, then nothing uses it again. The CI smoke job also checks the live data after
-- the last major collection (HSC_GC_STATS) stays small.
import System.Mem (performMajorGC)

{-# NOINLINE myCycle #-}
myCycle :: String -> String
myCycle xs = xs ++ myCycle xs

{-# NOINLINE walk #-}
walk :: Int -> String -> Char
walk 0 (x : _) = x
walk n (_ : xs) = walk (n - 1) xs
walk _ [] = '?'

{-# NOINLINE pick #-}
pick :: Int -> Char
pick n = walk n (myCycle "ab")

main :: IO ()
main = do
  let n = 2000000
  print (map pick [n, n - 1, n, n - 2])
  performMajorGC
  putStrLn "done"
