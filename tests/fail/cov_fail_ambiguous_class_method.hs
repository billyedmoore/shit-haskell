module Main where
bad :: String -> String
bad s = show (read s)
main :: IO ()
main = putStrLn (bad "1")
