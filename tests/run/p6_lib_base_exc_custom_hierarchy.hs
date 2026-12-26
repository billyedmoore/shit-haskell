{-# LANGUAGE ExistentialQuantification #-}
module Main where
import Control.Exception
import Data.Typeable

data SomeAppEx = forall e. Exception e => SomeAppEx e
instance Show SomeAppEx where show (SomeAppEx e) = show e
instance Exception SomeAppEx

data ParseEx = ParseEx String deriving Show
instance Exception ParseEx where
  toException = toException . SomeAppEx
  fromException x = do SomeAppEx e <- fromException x; cast e

data NetEx = NetEx Int deriving Show
instance Exception NetEx where
  toException = toException . SomeAppEx
  fromException x = do SomeAppEx e <- fromException x; cast e

main :: IO ()
main = do
  r1 <- try (throwIO (ParseEx "bad token")) :: IO (Either ParseEx ())
  print r1
  r2 <- try (throwIO (ParseEx "bad token")) :: IO (Either SomeAppEx ())
  print r2
  r3 <- try (throwIO (NetEx 404)) :: IO (Either ParseEx ())
  r4 <- try (throwIO (NetEx 404)) :: IO (Either SomeAppEx ())
  print (r4)
  _ <- try (pure r3) :: IO (Either SomeException (Either ParseEx ()))
  r5 <- catch (throwIO (NetEx 500) >> pure "no") (\(NetEx c) -> pure ("net:" ++ show c))
  putStrLn r5
