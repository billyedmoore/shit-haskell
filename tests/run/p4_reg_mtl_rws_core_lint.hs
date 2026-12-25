module Main where

import Control.Monad (when)
import Control.Monad.Identity (Identity, runIdentity)
import Control.Monad.RWS.Strict (RWS, ask, censor, get, listen, local, modify', runRWS, tell)
import Control.Monad.State.Strict (State, execState, modify)
import Control.Monad.Trans.Cont (Cont, callCC, runCont)
import Control.Monad.Trans.Except (ExceptT, catchE, runExceptT, throwE)

rwsProg :: Int -> RWS Int [String] Int Int
rwsProg n = do
  scale <- ask
  let go 0 = get
      go k = do
        modify' (+ (k * scale))
        tell ["k=" ++ show k]
        go (k - 1)
  a <- go n
  (b, subLog) <- listen (local (* 2) (go 2))
  c <- censor (map ("C:" ++)) (go 1)
  tell ["sub=" ++ show (length subLog)]
  pure (a + b + c)

stateProg :: [Int] -> Int
stateProg xs = execState (mapM_ (\x -> modify (\s -> s * 3 + x)) xs) 1

contProg :: [Int] -> String
contProg xs = runCont (callCC $ \exit -> go exit xs 0) id
  where
    go _ [] acc = pure ("done:" ++ show acc)
    go exit (y : ys) acc = do
      when (y < 0) (exit ("abort:" ++ show y ++ "@" ++ show acc))
      go exit ys (acc + y)

exceptProg :: Int -> ExceptT String Identity Int
exceptProg x =
  (if x < 0 then throwE ("neg:" ++ show x) else pure (x * 10))
    `catchE` \err ->
      if err == "neg:-1"
        then pure (-100)
        else throwE ("rethrow:" ++ err)

main :: IO ()
main = do
  print (runRWS (rwsProg 4) 3 0)
  print (stateProg [2, 5, 1, 4])
  putStrLn (contProg [1, 2, 3, 4])
  putStrLn (contProg [10, 20, -3, 99])
  print (runIdentity (runExceptT (exceptProg 5)))
  print (runIdentity (runExceptT (exceptProg (-1))))
  print (runIdentity (runExceptT (exceptProg (-9))))
