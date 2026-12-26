module Main (main) where

data Pair = Pair { pA :: Int, pB :: Int }

mkHalf :: Pair
mkHalf = Pair { pA = 7 }

main :: IO ()
main = print (pA mkHalf)
