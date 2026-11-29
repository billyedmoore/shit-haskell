-- A binding evaluated only after an IO action is not certainly evaluated: the action may exit
-- first. `y` diverges, so evaluating it before `die'` would hang instead of exiting with 2.
import System.Exit

die' :: Int -> IO ()
die' n = if n > 0 then exitWith (ExitFailure n) else pure ()
{-# NOINLINE die' #-}

one :: Int
one = 1
{-# NOINLINE one #-}

main :: IO ()
main = do
  putStrLn "start"
  let y = length [1 ..]
  die' (one + 1)
  y `seq` print y
