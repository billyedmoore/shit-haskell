module Main where
import Control.Monad.Trans.Writer.Strict
import Data.Monoid (Sum(..))

main :: IO ()
main = do
  let act :: Writer (Sum Int) (Int, Sum Int)
      act = do
        tell (Sum 10)
        (x, w) <- listen (tell (Sum 5) >> pure (42 :: Int))
        censor (\(Sum n) -> Sum (n * 2)) (tell (Sum 3))
        pure (x, w)
  print (runWriter act)
