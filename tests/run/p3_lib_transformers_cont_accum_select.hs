module Main where

import Control.Monad (when)
import Control.Monad.RWS.Strict
import Control.Monad.Trans.Accum
import Control.Monad.Trans.Cont
import Control.Monad.Trans.Except
import Control.Monad.Trans.Maybe
import Control.Monad.Trans.Select
import Data.Functor.Identity (runIdentity)
import Data.Monoid (Sum(..))

-- Covers AccumT, SelectT, ContT (callCC), RWST, MaybeT, and ExceptT.

accumDemo :: (Int, Sum Int)
accumDemo = runIdentity $ runAccumT (do
  add (Sum 10)
  s1 <- look
  add (Sum (getSum s1 * 2))
  s2 <- looks getSum
  pure (s2 + 1)) (Sum 5)

-- SelectT search: find first element in a list satisfying a predicate
findWithSelect :: [Int] -> Int
findWithSelect xs = runSelect (select (\k -> case filter k xs of (y:_) -> y; [] -> -1)) (\n -> n > 10 && even n)

contDemo :: Int -> Int
contDemo x = (`runCont` id) $ callCC $ \exit -> do
  let y = x * 2
  when (y > 20) (exit (y + 100))
  pure (y + 1)

rwsDemo :: (Int, Int, [String])
rwsDemo = runRWS (do
  cfg <- ask
  modify (+ cfg)
  tell ["step1"]
  (v, w) <- listen (do
    modify (* 2)
    tell ["inner"]
    get)
  tell ["saw:" ++ concat w]
  pure v) 10 5

maybeExceptDemo :: Either String (Maybe Int)
maybeExceptDemo = runExcept $ runMaybeT $ do
  a <- MaybeT (pure (Just 10))
  b <- lift (catchE (throwE "err" >> pure 0) (\e -> pure (length e)))
  pure (a + b)

main :: IO ()
main = do
  print accumDemo
  print (findWithSelect [3, 7, 11, 14, 20], findWithSelect [1, 3, 5])
  print (contDemo 5, contDemo 15)
  print rwsDemo
  print maybeExceptDemo
