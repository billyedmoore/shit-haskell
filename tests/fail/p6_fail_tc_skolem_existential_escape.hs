{-# LANGUAGE ExistentialQuantification #-}
module Main where
data Any = forall a. Any a
escape (Any x) = x
main :: IO ()
main = pure ()
