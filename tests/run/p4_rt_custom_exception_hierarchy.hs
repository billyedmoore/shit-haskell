{-# LANGUAGE ExistentialQuantification #-}
module Main where

import Control.Exception
import Data.Typeable (cast)

data AppException = forall e. Exception e => AppException e
instance Show AppException where
  show (AppException e) = show e
instance Exception AppException

data DbError = DbError Int deriving (Eq, Show)
instance Exception DbError where
  toException = toException . AppException
  fromException se = do
    AppException e <- fromException se
    cast e

data NetError = NetError String deriving (Eq, Show)
instance Exception NetError where
  toException = toException . AppException
  fromException se = do
    AppException e <- fromException se
    cast e

classify :: IO a -> IO String
classify act =
  (act >> pure "ok") `catches`
    [ Handler (\(DbError c) -> pure ("db:" ++ show c))
    , Handler (\(AppException e) -> pure ("app:" ++ show e))
    ]

main :: IO ()
main = do
  r1 <- classify (throwIO (DbError 404))
  r2 <- classify (throwIO (NetError "timeout"))
  r3 <- try (throwIO (NetError "drop")) :: IO (Either DbError ())
  let r3' = case r3 of Left _ -> "db"; Right _ -> "ok"
  r4 <- handle (\(NetError s) -> pure ("net:" ++ s)) (throwIO (NetError "reset"))
  print (r1, r2, r3' `seq` r4)
