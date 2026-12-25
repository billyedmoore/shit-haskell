module Main where

import Control.Monad (when)
import Control.Monad.Identity (Identity, runIdentity)
import Control.Monad.RWS.Strict (RWST, ask, censor, get, listen, local, modify', runRWST, tell)
import qualified Control.Monad.State.Strict as S
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (ContT, callCC, runContT)
import Control.Monad.Trans.Except (ExceptT, catchE, runExceptT, throwE)

type Stack = RWST Int [String] Int (ExceptT String Identity)

stepStack :: Int -> Stack Int
stepStack x = do
  m <- ask
  when (x < 0) (lift (throwE ("bad:" ++ show x)))
  let v = x * m
  modify' (+ v)
  tell ["v=" ++ show v]
  pure v

runContExcept :: [Int] -> Either String String
runContExcept xs = runIdentity $ runExceptT $
  runContT (callCC $ \escape -> go escape xs 0) pure
  where
    go :: (String -> ContT String (ExceptT String Identity) String)
       -> [Int] -> Int -> ContT String (ExceptT String Identity) String
    go _ [] acc = pure ("ok:" ++ show acc)
    go escape (y : ys) acc
      | y == 0    = lift (throwE ("zero@" ++ show acc))
      | y < 0     = escape ("early:" ++ show y ++ ":" ++ show acc)
      | otherwise = go escape ys (acc + y)

stateInExcept :: [Int] -> Either String (Int, Int)
stateInExcept xs = runIdentity $ runExceptT $ flip S.runStateT 0 $ do
  let loop [] = S.get
      loop (y : ys) = do
        s <- S.get
        when (y < 0) (lift (throwE ("neg@" ++ show s)))
        S.put (s + y * 2)
        loop ys
  loop xs

main :: IO ()
main = do
  let prog = do
        a <- stepStack 2
        (b, ws) <- listen (local (+ 5) (stepStack 3))
        c <- censor (map ("X:" ++)) (stepStack 4)
        st <- get
        pure (a, b, c, st, ws)
  print (runIdentity (runExceptT (runRWST prog 10 1)))
  let recovered :: Either String (Int, Int, [String])
      recovered = runIdentity $ runExceptT $
        runRWST (stepStack (-4)) 2 9 `catchE` \e -> pure (0, -1, ["caught:" ++ e])
  print recovered
  print (runContExcept [1, 2, 3, 4])
  print (runContExcept [5, -2, 10])
  print (runContExcept [5, 0, 10])
  print (stateInExcept [1, 3, 5])
  print (stateInExcept [1, -3, 5])
