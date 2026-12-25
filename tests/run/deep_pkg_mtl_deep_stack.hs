module Main where

import Control.Monad (when)
import Control.Monad.Except (ExceptT, catchError, runExceptT, throwError)
import Control.Monad.Identity (Identity, runIdentity)
import Control.Monad.Reader (ReaderT, ask, local, runReaderT)
import Control.Monad.State.Strict (StateT, get, modify', runStateT)
import Control.Monad.Writer.Strict (WriterT, censor, listen, runWriterT, tell)

data Env = Env
  { envPrefix :: String
  , envMult   :: Int
  } deriving (Eq, Show)

type DeepM = ReaderT Env (WriterT [String] (StateT Int (ExceptT String Identity)))

runDeep :: Env -> Int -> DeepM a -> Either String ((a, [String]), Int)
runDeep env s0 m = runIdentity (runExceptT (runStateT (runWriterT (runReaderT m env)) s0))

op :: Int -> DeepM Int
op x = do
  Env pre mult <- ask
  when (x < 0) (throwError (pre ++ ":neg:" ++ show x))
  let v = x * mult
  modify' (+ v)
  tell [pre ++ ":" ++ show v]
  pure v

main :: IO ()
main = do
  let env0 = Env "root" 3
      prog = do
        a <- op 4
        (b, subLog) <- listen (local (\e -> e { envPrefix = "sub", envMult = envMult e * 2 }) (op 5))
        c <- censor (map ("[" ++)) (op 2)
        d <- op (-1) `catchError` \err -> do
               tell ["recovered:" ++ err]
               modify' (+ 100)
               pure (-1)
        st <- get
        pure (a, b, c, d, st, subLog)
  print (runDeep env0 10 prog)
  print (runDeep env0 0 (op 3 >> op (-9)))
