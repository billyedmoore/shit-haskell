{-# LANGUAGE FlexibleContexts #-}
module Main where

import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State.Strict
import Control.Monad.Writer.Strict

type App = ReaderT Int (WriterT [String] (StateT Int (Except String)))

step :: (MonadReader Int m, MonadWriter [String] m, MonadState Int m, MonadError String m) => Int -> m Int
step k = do
  cfg <- ask
  cur <- get
  tell ["k=" ++ show k]
  if cur + k > cfg
    then throwError "overflow"
    else do
      put (cur + k)
      pure (cur + k)

runApp :: Int -> Int -> App a -> Either String ((a, [String]), Int)
runApp cfg st m = runExcept (runStateT (runWriterT (runReaderT m cfg)) st)

main :: IO ()
main = do
  let r1 = runApp 10 0 (step 3 >> step 4)
      r2 = runApp 5 0 (step 3 >> step 4)
      r3 = runApp 5 0 (catchError (step 3 >> step 4) (\e -> tell ["caught:" ++ e] >> get))
  print (r1, r2, r3)
