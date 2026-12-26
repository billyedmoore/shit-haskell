module Main where
import Control.Monad.Trans.Accum
import Control.Monad.Trans.Select
import Data.Monoid (Sum(..))

main :: IO ()
main = do
  let acc = runAccum (do
        add (Sum (5 :: Int))
        x <- look
        add (Sum 10)
        y <- looks getSum
        pure (getSum x, y)) (Sum 1)
  print acc
  let sel = select (\p -> if p (2 :: Int) then 2 else 3)
      r1 = runSelect sel even
      r2 = runSelect sel odd
  print (r1, r2)
