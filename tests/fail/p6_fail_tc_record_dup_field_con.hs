module Main where
data R = R { rA :: Int, rB :: Bool }
bad :: R
bad = R { rA = 1, rA = 2, rB = True }
main :: IO ()
main = pure ()
