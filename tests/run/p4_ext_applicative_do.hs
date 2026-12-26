{-# LANGUAGE ApplicativeDo #-}
module Main where

data Box a = Box a deriving Show

instance Functor Box where
  fmap f (Box x) = Box (f x)

instance Applicative Box where
  pure = Box
  Box f <*> Box x = Box (f x)

compute :: Box Int
compute = do
  x <- Box 10
  y <- Box 32
  pure (x + y)

main :: IO ()
main = print compute
