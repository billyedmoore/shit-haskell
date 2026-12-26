{-# LANGUAGE TraditionalRecordSyntax #-}
module Main where

data Point = Point { px :: Int, py :: Int } deriving (Show, Eq)

main :: IO ()
main = do
  let p = Point { px = 3, py = 4 }
      q = p { px = 10 }
  print (p, q, px q + py q)
