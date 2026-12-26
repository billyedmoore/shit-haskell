{-# LANGUAGE NoImplicitPrelude #-}
module Main where
import Prelude (IO, Int, Show, print)
import qualified Prelude as P

(+) :: Int -> Int -> Int
x + y = x P.* y

main :: IO ()
main = print (6 + 7)
