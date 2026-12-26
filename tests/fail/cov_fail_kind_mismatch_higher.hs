module Main where
data Higher (f :: * -> *) = Higher (f Int)
bad :: Higher Either
bad = undefined
main :: IO ()
main = pure ()
