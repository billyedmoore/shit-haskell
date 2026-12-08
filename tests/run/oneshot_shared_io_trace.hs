-- A shared IO action's pure work runs once however often the action runs: the state lambda of
-- IO's bind is one-shot, but the `let` around the action must not move inside it.
import Control.Monad (replicateM_)
import Debug.Trace (trace)

act :: IO ()
act = let x = trace "eval" (sum [1 .. 100000 :: Int]) in print x >> print x
{-# NOINLINE act #-}

main :: IO ()
main = replicateM_ 3 act
