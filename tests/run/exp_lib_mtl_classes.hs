{-# LANGUAGE FlexibleContexts #-}
module Main where
import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State.Strict
import Control.Monad.Writer.Strict

work :: (MonadReader Int m, MonadState Int m, MonadWriter [String] m, MonadError String m) => m Int
work = do
  step <- ask
  modify' (+ step)
  v <- get
  tell ["v=" ++ show v]
  if v < 0 then throwError "neg" else pure (v + 1)

main :: IO ()
main = do
  let run r s = runExcept (runWriterT (runStateT (runReaderT work r) s))
  print (run 7 3)
  print (run (-20) 3)
