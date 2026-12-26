{-# LANGUAGE FlexibleContexts #-}
module Main where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT(..), runMaybeT)
import Control.Monad.Trans.Cont (ContT(..), runContT, callCC)
import Control.Monad.RWS.Strict (RWS, runRWS, ask, local, tell, listen, censor, get, put, modify)
import Control.Monad.Except (ExceptT, runExceptT, throwError, catchError)

rwsComp :: RWS Int [String] Int Int
rwsComp = do
  cfg <- ask
  modify (+ cfg)
  tell ["init"]
  (v, subLog) <- listen $ local (* 2) $ do
    c2 <- ask
    tell ["inner:" ++ show c2]
    s <- get
    put (s + c2)
    pure (s + c2)
  censor (map ("!" ++)) (tell ["saw:" ++ show (length subLog)])
  pure v

contEarly :: Int -> ContT r Maybe Int
contEarly n = callCC $ \exit -> do
  when' (n < 0) (exit (-1))
  x <- lift (Just (n * 2))
  when' (x > 10) (exit 100)
  pure (x + 1)
  where
    when' True act = act
    when' False _  = pure ()

exceptComp :: Int -> ExceptT String (MaybeT IO) Int
exceptComp n =
  (if n == 0 then throwError "zero" else pure (100 `div` n))
  `catchError` (\e -> if e == "zero" then pure (-1) else throwError e)

main :: IO ()
main = do
  print (runRWS rwsComp 10 5)
  print [runContT (contEarly n) pure | n <- [-3, 2, 7]]
  r0 <- runMaybeT (runExceptT (exceptComp 0))
  r4 <- runMaybeT (runExceptT (exceptComp 4))
  print (r0, r4)
