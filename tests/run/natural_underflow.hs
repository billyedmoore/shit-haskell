-- Natural arithmetic that would go below zero raises 'arithmetic underflow' (as GHC's
-- naturalSubThrow, naturalNegate and integerToNaturalThrow do) instead of wrapping to the
-- absolute value; results at or above zero, and big values, are unchanged.
import Control.Exception
import Numeric.Natural

try' :: Natural -> IO ()
try' x = do
  r <- try (evaluate x)
  case r of
    Left e -> putStrLn ("caught: " ++ show (e :: ArithException))
    Right v -> print v

main :: IO ()
main = do
  mapM_ try' [3 - 1, 1 - 1, 0 - 1, 2 - 3, 1 - 2 ^ (70 :: Int), 2 ^ (70 :: Int) - 1]
  mapM_ try' [negate 0, negate 5, fromInteger (-1), fromInteger (-(2 ^ (80 :: Int))), fromInteger 7]
  mapM_ try' [pred 1, pred 0, fromIntegral (-3 :: Int), fromIntegral (4 :: Int), subtract 4 3]
  print (sum [0 .. 10 :: Natural], product [1 .. 25 :: Natural])
