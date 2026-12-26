{-# LANGUAGE FlexibleContexts #-}
module Main (main) where

import Control.Monad.Accum (MonadAccum(..))
import Control.Monad.Except (MonadError(..), ExceptT, runExceptT)
import Control.Monad.Reader (MonadReader(..), ReaderT, runReaderT)
import qualified Control.Monad.RWS.CPS as RWSC
import Control.Monad.Select (MonadSelect(..))
import qualified Control.Monad.State.Lazy as SL
import Control.Monad.Trans.Accum (Accum, runAccum)
import Control.Monad.Trans.Maybe (MaybeT, runMaybeT)
import Control.Monad.Trans.Select (Select, runSelect)
import qualified Control.Monad.Trans.Writer.CPS as WCPST
import qualified Control.Monad.Writer.CPS as WCPS
import Data.Monoid (Sum(..))

type App = ReaderT Int (ExceptT String (WCPS.WriterT [String] (SL.State Int)))

runApp :: Int -> Int -> App a -> ((Either String a, [String]), Int)
runApp cfg st m = SL.runState (WCPST.runWriterT (runExceptT (runReaderT m cfg))) st

work :: App Int
work = do
  cfg <- ask
  s0 <- SL.get
  WCPS.tell ["init:" ++ show s0]
  v <- catchError
    (local (+ 10) $ do
      c' <- ask
      SL.put (s0 + c')
      WCPS.tell ["in-try"]
      throwError "boom")
    (\e -> do
      WCPS.tell ["caught:" ++ e]
      SL.get)
  WCPS.censor (map ("log:" ++)) (WCPS.tell ["done"])
  pure (v + cfg)

main :: IO ()
main = do
  print (runApp 5 100 work)

  -- MonadAccum + MonadSelect stacked with MaybeT (exercises LiftingAccum/LiftingSelect)
  let acc :: MaybeT (Accum (Sum Int)) Int
      acc = add (Sum 3) >> look >>= \(Sum n) -> add (Sum 4) >> pure (n * 10)
  print (runAccum (runMaybeT acc) (Sum 2))

  let sel :: MaybeT (Select Bool) Int
      sel = select (\k -> case [x | x <- [1..10], k x] of
                            (y:_) -> y
                            []    -> 0)
  print (runSelect (runMaybeT sel) (\mx -> case mx of Just x -> x > 6; Nothing -> False))

  -- mtl RWS.CPS
  let rws = RWSC.runRWS (do
        r <- ask
        SL.modify (+ r)
        WCPS.tell [r]
        SL.get) (7 :: Int) (10 :: Int)
  print rws
