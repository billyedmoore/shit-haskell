module Main where
import Data.Coerce
data A = A Int
data B = B Int
bad :: A -> B
bad = coerce
main :: IO ()
main = pure ()
