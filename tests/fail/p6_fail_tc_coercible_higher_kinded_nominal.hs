module Main where
import Data.Coerce
newtype Age = Age Int
bad :: f Int -> f Age
bad = coerce
main :: IO ()
main = pure ()
