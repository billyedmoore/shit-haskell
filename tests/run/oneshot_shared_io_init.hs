-- An unsafePerformIO initialiser bound outside an IO action runs once, not once per run of the
-- action (its effect shows on stdout).
import Control.Monad (replicateM_)
import System.IO.Unsafe (unsafePerformIO)

counter :: Int -> IO ()
counter k = do
  let base = unsafePerformIO (putStrLn "init" >> pure (k * 10))
      step = do
        print base
        print (base + 1)
  replicateM_ 3 step
{-# NOINLINE counter #-}

main :: IO ()
main = do
  counter 4
  let shared = let v = unsafePerformIO (putStrLn "init2" >> pure (7 :: Int)) in print v >> print v
  replicateM_ 2 shared
