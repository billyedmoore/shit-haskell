module Main where
import Control.Monad.Trans.State.Lazy

main :: IO ()
main = do
  -- Lazy State allows infinite lazy streams!
  let gen :: State Int [Int]
      gen = do
        n <- get
        put (n + 1)
        rest <- gen
        pure (n * 2 : rest)
  print (take 10 (evalState gen 1))
