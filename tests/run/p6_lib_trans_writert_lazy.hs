module Main where
import Control.Monad.Trans.Writer.Lazy

main :: IO ()
main = do
  -- Lazy Writer streams log lazily without forcing entire computation!
  let inf :: Int -> Writer [Int] ()
      inf n = tell [n] >> inf (n + 1)
  print (take 8 (execWriter (inf 1)))
  let (a, w) = runWriter (tell "a" >> pass (pure ((1 :: Int, "x"), (++ "!"))))
  print (a, w)
