{-# LANGUAGE ExistentialQuantification, ScopedTypeVariables #-}
module Main where

import Control.Exception
import Data.IORef
import Data.Typeable (cast)

-- 3-level exception hierarchy: SomeException -> AppEx -> (AuthEx | ParseEx)
data AppEx = forall e. Exception e => AppEx e

instance Show AppEx where
  show (AppEx e) = "AppEx(" ++ show e ++ ")"

instance Exception AppEx

data AuthEx = AuthEx String deriving Show
instance Exception AuthEx where
  toException = toException . AppEx
  fromException se = do
    AppEx e <- fromException se
    cast e

data ParseEx = ParseEx Int deriving Show
instance Exception ParseEx where
  toException = toException . AppEx
  fromException se = do
    AppEx e <- fromException se
    cast e

main :: IO ()
main = do
  -- Catch leaf as specific, as parent AppEx, and verify non-matching sibling isn't caught
  r1 <- try (throwIO (AuthEx "denied")) :: IO (Either AuthEx ())
  r2 <- try (throwIO (AuthEx "denied")) :: IO (Either AppEx ())
  r3 <- try (try (throwIO (AuthEx "denied")) :: IO (Either ParseEx ())) :: IO (Either AppEx (Either ParseEx ()))
  print (r1, r2, r3)
  -- catches with multiple handlers
  let handleMany act = act `catches`
        [ Handler (\(AuthEx s) -> pure ("auth:" ++ s))
        , Handler (\(ParseEx n) -> pure ("parse:" ++ show n))
        , Handler (\(e :: AppEx) -> pure ("app:" ++ show e))
        ]
  handleMany (throwIO (ParseEx 42)) >>= putStrLn
  handleMany (throwIO (AuthEx "bad-token")) >>= putStrLn
  -- Nested bracket / onException / finally LIFO order
  logRef <- newIORef ([] :: [String])
  let push s = modifyIORef' logRef (++ [s])
  res <- try $
    bracket (push "acq1") (\_ -> push "rel1") $ \_ ->
      bracket (push "acq2") (\_ -> push "rel2") $ \_ ->
        (push "body" >> throwIO (ParseEx 7)) `onException` push "onEx" `finally` push "fin"
  print (res :: Either ParseEx ())
  readIORef logRef >>= print
  -- evaluate vs pure on bottom
  p1 <- try (let _ = pure (error "not-forced" :: Int) :: IO Int in pure "ok") :: IO (Either ErrorCall String)
  p2 <- try (evaluate (error "forced" :: Int)) :: IO (Either ErrorCall Int)
  print (p1, either (const "caught-bottom") show p2)
