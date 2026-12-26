module Main where
import Data.List (sort)
data NoOrd = NoOrd Int deriving (Eq, Show)
main :: IO ()
main = print (sort [NoOrd 2, NoOrd 1])
