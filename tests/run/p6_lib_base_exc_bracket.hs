module Main where
import Control.Exception
import Data.IORef

main :: IO ()
main = do
  ref <- newIORef ([] :: [String])
  let logS s = modifyIORef' ref (++ [s])
  v1 <- bracket (logS "acq1" >> pure (10 :: Int)) (\x -> logS ("rel1:" ++ show x)) (\x -> logS "use1" >> pure (x + 1))
  print v1
  r2 <- try $ bracket (logS "acq2") (\_ -> logS "rel2") (\_ -> logS "use2" >> throwIO (userError "fail")) :: IO (Either SomeException ())
  print (either (const "err") (const "ok") r2)
  r3 <- try $ (logS "body3" >> throwIO (userError "boom")) `onException` logS "onExc3" :: IO (Either SomeException ())
  print (either (const "err") (const "ok") r3)
  v4 <- (logS "body4" >> pure (42 :: Int)) `onException` logS "onExc4-should-not-run"
  print v4
  v5 <- (logS "body5" >> pure (99 :: Int)) `finally` logS "fin5"
  print v5
  print =<< readIORef ref
