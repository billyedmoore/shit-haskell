module Main where
data R = R { rA :: Int }
bad :: R -> R
bad r = r { rZ = 2 }
main :: IO ()
main = pure ()
