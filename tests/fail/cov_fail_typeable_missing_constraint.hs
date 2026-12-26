module Main where
import Data.Typeable (Typeable, cast)
bad :: a -> Maybe Int
bad x = cast x
main :: IO ()
main = pure ()
