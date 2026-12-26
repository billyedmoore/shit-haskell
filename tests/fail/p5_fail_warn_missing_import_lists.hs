module Main (main) where

import Data.Maybe

main :: IO ()
main = print (fromMaybe (0 :: Int) (Just 5))
