module Main where

import Control.Monad.Trans.Cont
import Control.Monad.Trans.Except

safeDiv :: Int -> Int -> Except String Int
safeDiv _ 0 = throwE "div0"
safeDiv a b = pure (a `div` b)

earlyExit :: Int -> Cont r Int
earlyExit n = callCC $ \exit -> do
  let x = n * 2
  if x > 10 then exit 999 else pure ()
  pure (x + 1)

main :: IO ()
main = do
  let e1 = runExcept (safeDiv 20 4)
      e2 = runExcept (catchE (safeDiv 20 0) (\msg -> pure (length msg))) :: Either String Int
      c1 = runCont (earlyExit 3) id
      c2 = runCont (earlyExit 8) id
  print (e1, e2, c1, c2)
