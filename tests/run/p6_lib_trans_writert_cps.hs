module Main where
import Control.Monad.Trans.Writer.CPS

main :: IO ()
main = do
  let act :: Writer [String] (Int, [String])
      act = do
        tell ["start"]
        (v, logged) <- listen (tell ["mid1", "mid2"] >> pure (7 :: Int))
        censor (map ("!" ++)) (tell ["end"])
        pure (v, logged)
  print (runWriter act)
