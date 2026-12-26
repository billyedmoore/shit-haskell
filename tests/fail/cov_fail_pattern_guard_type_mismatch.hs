module Main where
bad :: Int -> Int
bad x
  | Just y <- x = y
  | otherwise   = 0
main :: IO ()
main = print (bad 1)
