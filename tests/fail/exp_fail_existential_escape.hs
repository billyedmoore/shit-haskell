{-# LANGUAGE ExistentialQuantification #-}
module Main where

data Box = forall a. Box a

escape :: Box -> a
escape (Box x) = x

main :: IO ()
main = print (escape (Box (1 :: Int)) :: Int)
