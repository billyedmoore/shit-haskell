{-# LANGUAGE TypeApplications #-}
module Main where
import GHC.Magic.Dict (withDict)
class Two a where
  m1 :: a -> Int
  m2 :: a -> Int
bad :: Int
bad = withDict @(Two Int) (\(x :: Int) -> x) (m1 (1 :: Int))
main :: IO ()
main = print bad
