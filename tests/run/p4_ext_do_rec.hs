{-# LANGUAGE DoRec #-}
module Main where

knot :: Maybe [Int]
knot = do
  rec xs <- Just (1 : 2 : xs)
  return (take 6 xs)

main :: IO ()
main = print knot
