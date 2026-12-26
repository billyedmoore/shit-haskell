module Main where
import Data.Coerce
import P6Abs
bad :: Int -> Secret
bad = coerce
main :: IO ()
main = pure ()
