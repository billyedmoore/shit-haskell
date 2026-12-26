module Main where
import Control.Exception (SomeException, evaluate, try)
import Control.Monad.Trans.State.Strict

main :: IO ()
main = do
  let act :: State Int [Int]
      act = do
        a <- get
        modify' (+ 10)
        b <- gets (* 2)
        put (b + 1)
        c <- state (\s -> (s, s * 3))
        d <- get
        pure [a, b, c, d]
  print (runState act 5)
  -- Strict State forces state pair constructor at each bind:
  r <- try (evaluate (fst (runState (StateT (\_ -> error "strict-pair") >> pure (1 :: Int)) (0 :: Int)))) :: IO (Either SomeException Int)
  print (either (const "FORCED") show r)
