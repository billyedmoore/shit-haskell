module Main where
data R = R { rA :: Int }
bad :: R
bad = R { rA = 1, rZ = 2 }
main :: IO ()
main = pure ()
