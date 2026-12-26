module Main where

classify :: Int -> String
classify n
  | otherwise = "all:" ++ show n
classify 0 = "never"

main :: IO ()
main = putStrLn (classify 0)
