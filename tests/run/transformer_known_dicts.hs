-- Transformer instances used at known dictionaries (lazy State, ReaderT over State, Writer,
-- RWS): their dictionaries are built at compile time and their binds inlined. The lazy
-- monads stay lazy: a lazy State `mapM` over an infinite list streams, and an unused
-- undefined state or log is never forced.
import Control.Monad
import Control.Monad.RWS
import Control.Monad.Reader
import Control.Monad.State
import Control.Monad.Writer

countS :: [Int] -> State Int ()
countS = mapM_ (\x -> modify (+ x))
{-# NOINLINE countS #-}

stepR :: Int -> ReaderT Int (State Int) ()
stepR x = do
  k <- ask
  modify (+ (x * k))
{-# NOINLINE stepR #-}

checks :: [Int -> Writer [Int] ()]
checks = [\x -> when (even x) (tell [x]), \x -> when (x `mod` 7 == 0) (tell [x * 2])]
{-# NOINLINE checks #-}

runChecks :: [Int] -> [Int]
runChecks xs = execWriter (mapM_ (\x -> mapM_ (\f -> f x) checks) xs)
{-# NOINLINE runChecks #-}

rwsStep :: Int -> RWS Int [Int] Int Int
rwsStep x = (+) <$> asks (* x) <*> state (\s -> (s, s + 1))
{-# NOINLINE rwsStep #-}

numbered :: [a] -> State Int [(Int, a)]
numbered = mapM (\x -> state (\n -> ((n, x), n + 1)))
{-# NOINLINE numbered #-}

main :: IO ()
main = do
  print (execState (countS [1 .. 200000]) 0)
  print (execState (runReaderT (mapM_ stepR [1 .. 200000]) 3) 0)
  print (length (runChecks [1 .. 200000]), take 5 (runChecks [1 ..]))
  let (a, s, w) = runRWS (mapM rwsStep [1 .. 100000]) 2 0
  print (sum a, s, length w)
  -- Lazy State streams an infinite traversal; the final state is never needed.
  print (take 3 (evalState (numbered "abc" >> numbered (cycle "xy")) 0))
  -- An undefined initial state that is never used, and a log that is never looked at.
  print (evalState (return 'k') undefined)
  print (fst (runWriter (return 'w' :: Writer [Int] Char)))
