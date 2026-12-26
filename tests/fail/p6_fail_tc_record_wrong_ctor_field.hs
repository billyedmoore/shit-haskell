module Main where
data R = R1 { rA :: Int } | R2 { rB :: Bool }
bad :: R
bad = R1 { rB = True }
main :: IO ()
main = pure ()
