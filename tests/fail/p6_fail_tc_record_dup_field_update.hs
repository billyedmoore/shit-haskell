module Main where
data R = R { rA :: Int, rB :: Bool }
bad :: R -> R
bad r = r { rA = 1, rA = 2 }
main :: IO ()
main = pure ()
