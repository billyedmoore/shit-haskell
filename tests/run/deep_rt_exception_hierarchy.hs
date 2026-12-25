{-# LANGUAGE ExistentialQuantification, ScopedTypeVariables #-}
module Main where

import Control.Exception
  ( Exception (..)
  , Handler (..)
  , SomeException (..)
  , catches
  , handleJust
  , throwIO
  , tryJust
  )
import Data.Typeable (cast)

data SomeAppException = forall e. Exception e => SomeAppException e

instance Show SomeAppException where
  show (SomeAppException e) = "App(" ++ show e ++ ")"

instance Exception SomeAppException

appToException :: Exception e => e -> SomeException
appToException = toException . SomeAppException

appFromException :: Exception e => SomeException -> Maybe e
appFromException se = do
  SomeAppException e <- fromException se
  cast e

data DbErr = DbTimeout Int | DbConstraint String deriving (Eq, Show)

instance Exception DbErr where
  toException = appToException
  fromException = appFromException

data NetErr = NetRefused String | NetReset deriving (Eq, Show)

instance Exception NetErr where
  toException = appToException
  fromException = appFromException

runWithCatches :: IO String -> IO String
runWithCatches act =
  act `catches`
    [ Handler (\(e :: DbErr) -> pure ("db:" ++ show e))
    , Handler (\(e :: SomeAppException) -> pure ("app:" ++ show e))
    , Handler (\(e :: SomeException) -> pure ("other:" ++ show e))
    ]

main :: IO ()
main = do
  runWithCatches (throwIO (DbTimeout 500)) >>= putStrLn
  runWithCatches (throwIO (NetRefused "127.0.0.1")) >>= putStrLn
  runWithCatches (pure "clean") >>= putStrLn

  -- tryJust filtering only DbConstraint
  r1 <- tryJust (\e -> case e of DbConstraint s -> Just s; _ -> Nothing)
          (throwIO (DbConstraint "unique_email") :: IO ())
  print r1

  -- handleJust catching NetReset specifically
  r2 <- handleJust (\e -> case e of NetReset -> Just "reset-handled"; _ -> Nothing)
          pure
          (throwIO NetReset >> pure "never")
  putStrLn r2
