{-# LANGUAGE ExistentialQuantification #-}
module Main where

data Any = forall a. Any a

unbox (Any x) = x

main :: IO ()
main = pure ()
