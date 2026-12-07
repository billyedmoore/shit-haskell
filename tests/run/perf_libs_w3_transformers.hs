{-# LANGUAGE FlexibleContexts #-}
module Main where

import Control.Monad.Trans.State.Strict as SS
import Control.Monad.Trans.State.Lazy as SL
import Control.Monad.Trans.Reader as R
import Control.Monad.Trans.Except as E
import Control.Monad.Trans.Maybe as MB
import Data.Functor.Identity
import Control.Monad.State.Class as MS
import Control.Monad.Reader.Class as MR
import Control.Monad.Error.Class as ME

type App = SS.StateT Int (R.ReaderT Int (E.ExceptT String Identity))

runApp :: Int -> Int -> App a -> Either String (a, Int)
runApp env st m = runIdentity (E.runExceptT (R.runReaderT (SS.runStateT m st) env))

step :: Int -> App Int
step n = do
  e <- MR.ask
  e2 <- MR.asks (* 2)
  MS.modify' (+ (n + e))
  s <- MS.get
  if s > 1000
    then ME.throwError ("overflow:" ++ show s)
    else do
      x <- MR.local (+ 10) (MR.asks (+ s))
      return (x + e2)

main :: IO ()
main = do
  print (runApp 3 0 (mapM step [1..10]))
  print (runApp 50 900 (step 60 `ME.catchError` \err -> MS.put 7 >> return (length err)))
  print (SL.runState (do { SL.modify (+ 5); x <- SL.gets (* 2); SL.put (x + 1); return x }) 10)
  print (runIdentity (MB.runMaybeT (do { x <- pure (10 :: Int); y <- fmap (+ 5) (pure x); return (x + y) })))
  print (runIdentity (MB.runMaybeT (do { _ <- MB.MaybeT (pure (Nothing :: Maybe Int)); pure (99 :: Int) })))
  print (runIdentity (fmap (+ 1) (pure 41 :: Identity Int)))
