-- Thunks that divide two captured lazy Ints, made long before they are forced: by then the
-- collector has promoted them to the old generation, and their operands are still thunks. The
-- operands a division evaluates must be the ones it reads (the evaluated cells are written back
-- into the closure, old or young).
import Data.List (foldl')

churn :: Int -> Int
churn n = foldl' (\a x -> a + length (show x)) 0 [1 .. n]
{-# NOINLINE churn #-}

lazyInt :: Int -> Int
lazyInt n = sum [1 .. n] - sum [2 .. n] + n
{-# NOINLINE lazyInt #-}

divs :: Int -> Int -> [Int]
divs a b = [a `mod` b, a `div` b, a `rem` b, a `quot` b, b `mod` a]
{-# NOINLINE divs #-}

main :: IO ()
main = do
  let pairs = [ (lazyInt (4 * i + 1), lazyInt i) | i <- [1 .. 40] ]
      ts = concat [ divs a b | (a, b) <- pairs ]
  -- The thunks exist (the list is built), their operands are not evaluated yet.
  print (length ts)
  print (churn 2000000)
  print ts
  print (sum ts)
