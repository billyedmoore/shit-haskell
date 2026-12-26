module Main where
data R = R { rA :: !Int, rB :: Bool }
bad :: R
bad = R { rB = True }
main :: IO ()
main = pure ()
