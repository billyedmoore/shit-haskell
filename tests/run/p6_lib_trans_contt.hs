module Main where
import Control.Monad.Cont
import Control.Monad.Trans.Cont (reset, shift)

main :: IO ()
main = do
  let calc :: Int -> Cont r Int
      calc n = callCC $ \exit -> do
        let x = n * 2
        when (x > 10) (exit (x + 100))
        pure (x + 1)
      when True m = m
      when False _ = pure ()
  print (runCont (calc 3) id, runCont (calc 8) id)
  let shifted = runCont (reset (do x <- shift (\k -> pure (k 10 + k 20)); pure (x * 2))) id :: Int
  print shifted
