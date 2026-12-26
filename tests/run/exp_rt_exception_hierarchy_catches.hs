{-# LANGUAGE ExistentialQuantification #-}
module Main where
import Control.Exception
import Data.Typeable (cast)

data AppException = forall e. Exception e => AppException e

instance Show AppException where
  show (AppException e) = "App(" ++ show e ++ ")"

instance Exception AppException

appToException :: Exception e => e -> SomeException
appToException = toException . AppException

appFromException :: Exception e => SomeException -> Maybe e
appFromException x = do
  AppException a <- fromException x
  cast a

data NetErr = NetErr Int deriving (Show)
instance Exception NetErr where
  toException = appToException
  fromException = appFromException

data ParseErr = ParseErr String deriving (Show)
instance Exception ParseErr where
  toException = appToException
  fromException = appFromException

handleAny :: IO String -> IO String
handleAny act = act `catches`
  [ Handler (\(NetErr code) -> pure ("net:" ++ show code))
  , Handler (\(AppException e) -> pure ("app:" ++ show e))
  ]

main :: IO ()
main = do
  putStrLn =<< handleAny (throwIO (NetErr 404))
  putStrLn =<< handleAny (throwIO (ParseErr "bad-tok"))
  r <- try (throwIO (ParseErr "eof")) :: IO (Either AppException ())
  print (either show (const "ok") r)
  logRef <- pure ()
  r2 <- (throwIO (NetErr 500) `onException` putStrLn "on-exc")
          `catch` (\(NetErr c) -> pure ("caught:" ++ show c))
  putStrLn r2
  let _ = logRef
  r3 <- (pure "done" `finally` putStrLn "finally-ok")
  putStrLn r3
