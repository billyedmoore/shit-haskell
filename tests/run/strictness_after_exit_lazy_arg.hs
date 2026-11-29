-- A binding passed lazily into an IO action whose strict argument is a call, then forced
-- after it: the action exits first (with 3), so the diverging binding is never evaluated.
import System.Environment
import System.Exit
die2 :: Int -> Int -> IO ()
die2 n y = if n > 0 then exitWith (ExitFailure n) else print y
{-# NOINLINE die2 #-}
bump :: Int -> Int
bump k = k * 2 + 1
{-# NOINLINE bump #-}
main = do
  n <- fmap ((+ 1) . length) getArgs
  let y = length [n ..]
  die2 (bump n) y
  y `seq` print y
