module Main where

import Control.Monad (when)
import Control.Monad.Cont (ContT (..), callCC, runContT)
import Control.Monad.Except (ExceptT, catchError, runExceptT, throwError)
import Control.Monad.Identity (Identity, runIdentity)
import Control.Monad.RWS.Strict (RWST, ask, censor, get, listen, local, modify', runRWST, tell)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT (..), runMaybeT)

type App = RWST Int [String] Int (ExceptT String Identity)

step :: Int -> App Int
step x = do
  scale <- ask
  when (x < 0) (lift (throwError ("neg:" ++ show x)))
  let v = x * scale
  modify' (+ v)
  tell ["add:" ++ show v]
  pure v

runApp :: Int -> App a -> Either String (a, Int, [String])
runApp cfg m = runIdentity (runExceptT (runRWST m cfg 0))

earlyExit :: [Int] -> ContT String Identity String
earlyExit xs = callCC $ \exit -> do
  let go [] acc = pure ("sum=" ++ show acc)
      go (y : ys) acc = do
        when (y < 0) (exit ("stopped-at:" ++ show y ++ ",acc=" ++ show acc))
        go ys (acc + y)
  go xs 0

maybeLookup :: Int -> MaybeT Identity Int
maybeLookup n = do
  a <- MaybeT (pure (if even n then Just (n `div` 2) else Nothing))
  pure (a * 10)

main :: IO ()
main = do
  let prog = do
        a <- step 3
        (b, logs) <- listen (local (* 2) (step 4))
        c <- censor (map ("C:" ++)) (step 5)
        st <- get
        pure (a, b, c, st, logs)
  print (runApp 10 prog)
  print (runApp 10 (step 2 >> step (-1)))
  let recovered = runIdentity $ runExceptT $
        (runRWST (step (-7)) 1 0) `catchError` \e -> pure (0, -1, ["caught:" ++ e])
  print recovered
  print (runIdentity (runContT (earlyExit [1, 2, 3, 4]) pure))
  print (runIdentity (runContT (earlyExit [10, 20, -5, 99]) pure))
  print (runIdentity (runMaybeT (maybeLookup 6)), runIdentity (runMaybeT (maybeLookup 7)))
