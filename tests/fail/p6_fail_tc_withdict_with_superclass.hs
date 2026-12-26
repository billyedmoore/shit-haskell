{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Magic.Dict (withDict)
class Eq a => Sub a where
  sub :: a -> Int
bad :: Int
bad = withDict @(Sub Int) (\(x :: Int) -> x) (sub (1 :: Int))
main :: IO ()
main = print bad
