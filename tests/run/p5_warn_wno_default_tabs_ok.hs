module Main (main) where

overlap :: Int -> Int
overlap _ = 1
overlap 0 = 2

main :: IO ()
main = do
	print (overlap 0)
