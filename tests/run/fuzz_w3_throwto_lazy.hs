module Main where

import Control.Concurrent
import Control.Exception
import Control.Monad (replicateM_)

data TokExc = TokExc Int deriving (Show, Eq)
instance Exception TokExc

main :: IO ()
main = do
  -- 1. throwTo dead thread with bottom SomeException must NOT force exception in thrower
  deadDone <- newEmptyMVar
  deadTid <- forkIO (putMVar deadDone ())
  takeMVar deadDone
  replicateM_ 5 yield
  rDead <- try (throwTo deadTid (error "dead-bottom" :: SomeException)) :: IO (Either SomeException ())
  putStrLn $ "dead:" ++ either (const "err") (const "ok") rDead

  -- 2. throwTo live thread with bottom SomeException must succeed in thrower and wake target with exception
  mv <- newEmptyMVar :: IO (MVar ())
  done <- newEmptyMVar :: IO (MVar String)
  tid <- forkIO $ do
    r <- try (takeMVar mv) :: IO (Either SomeException ())
    putMVar done $ either (const "target-caught") (const "target-ok") r
  replicateM_ 5 yield
  rLive <- try (throwTo tid (error "live-bottom" :: SomeException)) :: IO (Either SomeException ())
  putStrLn $ "live-thrower:" ++ either (const "err") (const "ok") rLive
  putMVar mv ()
  putStrLn =<< takeMVar done

  -- 3. throwTo live thread with bottom typed Exception (SomeException (error ...))
  mv2 <- newEmptyMVar :: IO (MVar ())
  done2 <- newEmptyMVar :: IO (MVar String)
  tid2 <- forkIO $ do
    r <- try (takeMVar mv2) :: IO (Either SomeException ())
    case r of
      Left (SomeException e) -> do
        rEv <- try (evaluate (length (show e))) :: IO (Either ErrorCall Int)
        putMVar done2 $ either (\(ErrorCall msg) -> "target2-err:" ++ takeWhile (/= '\n') msg) (const "target2-show") rEv
      Right () -> putMVar done2 "target2-ok"
  replicateM_ 5 yield
  rLive2 <- try (throwTo tid2 (error "tok-bottom" :: TokExc)) :: IO (Either ErrorCall ())
  putStrLn $ "live2-thrower:" ++ either (const "err") (const "ok") rLive2
  putMVar mv2 ()
  putStrLn =<< takeMVar done2
