module Main where
import Data.Ix
data T = A Int | B Bool deriving (Eq, Ord, Ix)
main :: IO ()
main = pure ()
