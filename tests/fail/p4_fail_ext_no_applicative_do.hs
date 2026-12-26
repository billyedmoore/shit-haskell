{-# LANGUAGE NoApplicativeDo #-}
module Main where
data Box a = Box a
instance Functor Box where fmap f (Box x) = Box (f x)
instance Applicative Box where pure = Box; Box f <*> Box x = Box (f x)
compute :: Box Int
compute = do
  x <- Box 1
  pure x
main :: IO ()
main = pure ()
