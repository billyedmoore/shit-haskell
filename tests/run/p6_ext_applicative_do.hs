{-# LANGUAGE ApplicativeDo #-}
module Main where

data Box a = Box String a deriving Show

instance Functor Box where
  fmap f (Box s x) = Box s (f x)

instance Applicative Box where
  pure = Box ""
  Box s1 f <*> Box s2 x = Box (s1 ++ s2) (f x)

prog :: Box Int
prog = do
  a <- Box "A" 10
  b <- Box "B" 20
  c <- Box "C" 12
  pure (a + b + c)

main :: IO ()
main = print prog
