module Main where

import Data.Maybe

unusedVal = 123
incomplete True = 1

main :: IO ()
main = do
	let unusedLoc = 5 :: Int
	print (incomplete True)
