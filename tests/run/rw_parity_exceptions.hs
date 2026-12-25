{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Control.Exception
import Data.IORef

data AppError
  = NotFound String
  | PermDenied Int
  deriving (Eq, Show)

instance Exception AppError

data NetError = Timeout Int deriving (Eq, Show)

instance Exception NetError

{-# NOINLINE divInt #-}
divInt :: Int -> Int -> Int
divInt = div

main :: IO ()
main = do
  events <- newIORef ([] :: [String])
  let logEv s = modifyIORef' events (++ [s])

  -- Masking state transitions
  s0 <- getMaskingState
  (s1, s2, s3) <- mask $ \restore -> do
    a <- getMaskingState
    b <- restore getMaskingState
    c <- uninterruptibleMask $ \urestore -> do
      u1 <- getMaskingState
      u2 <- urestore getMaskingState
      pure (u1, u2)
    pure (a, b, c)
  print (s0, s1, s2, s3)

  -- bracket normal & exception paths
  res1 <- bracket
    (logEv "acq1" >> pure (10 :: Int))
    (\h -> logEv ("rel1:" ++ show h))
    (\h -> logEv ("use1:" ++ show h) >> pure (h * 2))
  print res1

  res2 <- try $ bracket
    (logEv "acq2" >> pure (20 :: Int))
    (\h -> logEv ("rel2:" ++ show h))
    (\_ -> logEv "use2-throw" >> throwIO (NotFound "cfg"))
  print (res2 :: Either AppError Int)

  -- bracketOnError vs finally vs onException
  res3 <- bracketOnError
    (logEv "boe-ok-acq" >> pure (1 :: Int))
    (\_ -> logEv "boe-ok-rel")
    (\n -> pure (n + 5))
  print res3

  res4 <- try $
    (logEv "oe-body" >> throwIO (PermDenied 403))
      `onException` logEv "oe-handler"
      `finally` logEv "oe-finally"
  print (res4 :: Either AppError ())

  -- catches with multiple Handlers
  let dispatch act =
        act `catches`
          [ Handler (\(e :: AppError) -> pure ("App:" ++ show e))
          , Handler (\(e :: NetError) -> pure ("Net:" ++ show e))
          , Handler (\(e :: ArithException) -> pure ("Arith:" ++ show e))
          , Handler (\(ErrorCall m) -> pure ("Err:" ++ m))
          ]

  dispatch (throwIO (NotFound "x")) >>= putStrLn
  dispatch (throwIO (Timeout 500)) >>= putStrLn
  dispatch (evaluate (divInt 10 0) >> pure "ok") >>= putStrLn
  dispatch (evaluate (divInt minBound (-1)) >> pure "ok") >>= putStrLn
  dispatch (evaluate (error "boom-msg") >> pure "ok") >>= putStrLn
  dispatch (pure "normal-ok") >>= putStrLn

  readIORef events >>= print
