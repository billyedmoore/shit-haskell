{-# LANGUAGE NoStarIsType, KindSignatures #-}
module Main where
data Box (a :: *) = Box a
main :: IO ()
main = pure ()
