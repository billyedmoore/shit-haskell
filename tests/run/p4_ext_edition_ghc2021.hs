{-# LANGUAGE GHC2021 #-}
module Main where
import Data.List qualified as L
import GHC.Generics (Generic)

data Pair = Pair Int Int deriving (Show, Generic)

main :: IO ()
main = do
  let xs = L.sort [0b1010, 1_000, 42 :: Int]
      f = (, "ok")
      h = 0x1.8p3 :: Double
  print (xs, f (read @Int "7"), h, Pair 1 2)
