module Main where
import Control.Monad.Fix
import Control.Monad.Trans.Reader
import Control.Monad.Trans.State.Lazy
import Control.Monad.Trans.Writer.Lazy

main :: IO ()
main = do
  let r :: [Int]
      r = take 8 $ runReader (mfix (\xs -> do step <- ask; pure (1 : map (+ step) xs))) 3
      s :: [Int]
      s = take 8 $ evalState (mfix (\xs -> do n <- get; put (n + 1); pure (n : map (+ 10) xs))) 0
      (wVal, wLog) = runWriter (mfix (\xs -> tell ["ok"] >> pure (1 : take 5 (map (* 2) xs))))
  print (r, s, wVal :: [Int], wLog)
