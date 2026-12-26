module Main where
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont
import Control.Monad.Trans.Except
import Control.Monad.Trans.Reader
import Control.Monad.Trans.State.Strict
import Control.Monad.Trans.Writer.Strict

type Stack a = ReaderT Int (StateT Int (WriterT [String] (ExceptT String IO))) a

runStack :: Int -> Int -> Stack a -> IO (Either String ((a, Int), [String]))
runStack r s m = runExceptT (runWriterT (runStateT (runReaderT m r) s))

prog :: Bool -> Stack Int
prog failNow = do
  cfg <- ask
  lift $ modify' (+ cfg)
  cur <- lift get
  lift . lift $ tell ["cur=" ++ show cur]
  if failNow
    then lift . lift . lift $ throwE "aborted"
    else pure (cur * 2)

contTest :: Int -> Int
contTest n = (`runCont` id) $ callCC $ \exit -> do
  let x = n + 10
  if x > 15 then exit (x * 100) else pure (x + 1)

main :: IO ()
main = do
  print =<< runStack 5 10 (prog False)
  print =<< runStack 5 10 (prog True)
  print (contTest 2, contTest 10)
