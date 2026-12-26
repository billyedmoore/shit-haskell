{-# LANGUAGE ExistentialQuantification, ScopedTypeVariables #-}
module Main (main) where

import Control.Concurrent
import Control.Exception
import Data.IORef
import Data.Typeable (cast)
import System.Timeout (timeout)

-- Custom exception hierarchy
data AppException = forall e. Exception e => AppException e
instance Show AppException where
  show (AppException e) = "App(" ++ show e ++ ")"
instance Exception AppException

data SubA = SubA Int deriving (Show)
instance Exception SubA where
  toException = toException . AppException
  fromException x = do
    AppException a <- fromException x
    cast a

data SubB = SubB String deriving (Show)
instance Exception SubB where
  toException = toException . AppException
  fromException x = do
    AppException a <- fromException x
    cast a

main :: IO ()
main = do
  -- Masking states
  ms0 <- getMaskingState
  ms1 <- mask $ \restore -> do
    mIn <- getMaskingState
    mOut <- restore getMaskingState
    pure (mIn, mOut)
  ms2 <- uninterruptibleMask $ \restore -> do
    mIn <- getMaskingState
    mOut <- restore getMaskingState
    pure (mIn, mOut)
  print (ms0, ms1, ms2)

  -- Custom exception hierarchy & catches
  r1 <- catches (throwIO (SubA 7) >> pure "none")
    [ Handler (\(SubB s) -> pure ("SubB:" ++ s))
    , Handler (\(SubA n) -> pure ("SubA:" ++ show n))
    ]
  r2 <- catch (throwIO (SubB "hi") >> pure "none")
    (\(e :: AppException) -> pure ("caught:" ++ show e))
  r3 <- catch (evaluate (error "boom" :: Int) >> pure "ok")
    (\(_ :: ErrorCall) -> pure "caught-error")
  print (r1, r2, r3)

  -- bracket / bracketOnError / finally / onException ordering
  logRef <- newIORef ([] :: [String])
  let push s = modifyIORef' logRef (++ [s])
  _ <- try @SomeException $
    bracket (push "acq") (\_ -> push "rel") $ \_ ->
      onException
        (finally (push "body" >> throwIO (SubA 1)) (push "fin"))
        (push "onEx")
  _ <- try @SomeException $
    bracketOnError (push "boe-acq") (\_ -> push "boe-rel") (\_ -> throwIO (SubB "x"))
  _ <- bracketOnError (push "boe2-acq") (\_ -> push "boe2-rel") (\_ -> push "boe2-ok")
  print =<< readIORef logRef

  -- throwTo under mask_ is delayed until unmask / interruptible op
  ready <- newEmptyMVar
  done  <- newEmptyMVar
  gate  <- newEmptyMVar
  tLog  <- newIORef ([] :: [String])
  tid <- forkIO $ do
    r <- try @AsyncException $ mask $ \restore -> do
      putMVar ready ()
      -- busy work under mask; throwTo from main waits until restore
      takeMVar gate
      modifyIORef' tLog (++ ["after-gate"])
      restore (threadDelay 200000 >> modifyIORef' tLog (++ ["unreached"]))
    modifyIORef' tLog (++ [either show (const "ok") r])
    putMVar done ()
  takeMVar ready
  -- Send async exception while child is waiting on gate? No, takeMVar is interruptible!
  -- Wait: inside mask, takeMVar IS interruptible, so use uninterruptibleMask_ to guarantee deferral.
  putMVar gate ()
  threadDelay 10000
  throwTo tid ThreadKilled
  takeMVar done
  print =<< readIORef tLog

  -- System.Timeout: fast succeeds, slow times out
  tFast <- timeout 500000 (pure (123 :: Int))
  blockMv <- newEmptyMVar :: IO (MVar Int)
  tSlow <- timeout 20000 (takeMVar blockMv)
  print (tFast, tSlow)
