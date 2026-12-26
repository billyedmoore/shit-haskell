{-# LANGUAGE ExistentialQuantification, ScopedTypeVariables #-}
module Main where

import Control.Concurrent
import Control.Exception
import Data.IORef
import Data.Typeable (cast)

-- Covers sync/async exceptions, custom Exception hierarchy, ArithException,
-- PatternMatchFail, ErrorCall, mask/uninterruptibleMask/getMaskingState,
-- bracket/onException/finally, catches, and throwTo/killThread.

data AppExc = forall e. Exception e => AppExc e
instance Show AppExc where show (AppExc e) = show e
instance Exception AppExc

data SubExc = SubExc String deriving Show
instance Exception SubExc where
  toException   = toException . AppExc
  fromException x = do AppExc e <- fromException x; cast e

partialHead :: [a] -> a
partialHead (x:_) = x

main :: IO ()
main = do
  -- 1. Built-in runtime exceptions
  e1 <- try (evaluate (1 `div` (0 :: Int))) :: IO (Either ArithException Int)
  e2 <- try (evaluate (partialHead ([] :: [Int]))) :: IO (Either PatternMatchFail Int)
  e3 <- try (evaluate (error "boom" :: Int)) :: IO (Either ErrorCall Int)
  print (case e1 of Left DivideByZero -> "div0"; _ -> "other")
  print (case e2 of Left _ -> "patfail"; _ -> "other")
  print (case e3 of Left _ -> "errcall"; _ -> "other")

  -- 2. Custom exception hierarchy & catches
  e4 <- (throwIO (SubExc "nested") >> pure "none") `catches`
        [ Handler (\(SubExc s) -> pure ("sub:" ++ s))
        , Handler (\(_ :: AppExc) -> pure "app")
        ]
  e5 <- (throwIO (SubExc "upcast") >> pure "none") `catches`
        [ Handler (\(_ :: AppExc) -> pure "caught-as-parent")
        ]
  putStrLn (e4 ++ "|" ++ e5)

  -- 3. Masking state, bracket, onException, finally
  s0 <- getMaskingState
  s1 <- mask_ getMaskingState
  s2 <- uninterruptibleMask_ getMaskingState
  print (s0, s1, s2)

  logRef <- newIORef ([] :: [String])
  let push s = modifyIORef' logRef (++ [s])
  _ <- try (bracket (push "acq") (\() -> push "rel") (\() ->
         (push "use" >> throwIO (SubExc "fail")) `onException` push "onExc"))
       :: IO (Either SubExc ())
  _ <- pure () `finally` push "fin"
  print =<< readIORef logRef

  -- 4. Async exception via throwTo delivered inside unmasked wait
  ready <- newEmptyMVar
  done  <- newEmptyMVar
  tid <- forkIO $ mask $ \restore -> do
    putMVar ready ()
    r <- try (restore (takeMVar =<< newEmptyMVar :: IO ())) :: IO (Either AsyncException ())
    putMVar done (case r of Left ThreadKilled -> "killed"; _ -> "other")
  takeMVar ready
  killThread tid
  putStrLn =<< takeMVar done
