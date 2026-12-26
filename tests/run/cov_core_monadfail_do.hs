module Main where

import Control.Monad.Fail (MonadFail(..))

-- Custom MonadFail capturing failure message
newtype Track a = Track { runTrack :: Either String a } deriving (Eq, Show)

instance Functor Track where
  fmap f (Track e) = Track (fmap f e)

instance Applicative Track where
  pure = Track . Right
  Track f <*> Track x = Track (f <*> x)

instance Monad Track where
  Track (Left e) >>= _ = Track (Left e)
  Track (Right x) >>= k = k x

instance MonadFail Track where
  fail msg = Track (Left ("FAIL:" ++ msg))

-- A Monad WITHOUT MonadFail: irrefutable ~ and let patterns must still work in do!
newtype NoFail a = NoFail { runNoFail :: a } deriving Show

instance Functor NoFail where fmap f (NoFail x) = NoFail (f x)
instance Applicative NoFail where
  pure = NoFail
  NoFail f <*> NoFail x = NoFail (f x)
instance Monad NoFail where
  NoFail x >>= k = k x

useNoFail :: NoFail Int
useNoFail = do
  (a, b) <- NoFail (3, 4)
  ~(Just c) <- NoFail (Just 10)
  let d = a + b + c
  pure d

refutableTrack :: Maybe Int -> Track Int
refutableTrack m = do
  Just x <- pure m
  pure (x * 2)

main :: IO ()
main = do
  print (runNoFail useNoFail)
  print (runTrack (refutableTrack (Just 21)))
  print (case runTrack (refutableTrack Nothing) of Left _ -> "failed-as-expected"; Right v -> show v)
  print (do { Just x <- Just (Nothing :: Maybe Int); pure x })
  print (do { Just x <- [Just 1, Nothing, Just 3 :: Maybe Int]; pure (x * 10) })
