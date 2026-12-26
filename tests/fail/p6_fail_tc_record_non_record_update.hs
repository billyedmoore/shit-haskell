module Main where
data R = R { rA :: Int }
bad :: Int -> R
bad x = x { rA = 2 }
main :: IO ()
main = pure ()
