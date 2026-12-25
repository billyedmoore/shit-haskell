module Main where

data Rec = Rec { rX :: !Int, rY :: !Bool } deriving Show

bad :: Rec
bad = Rec { rX = 1, rZ = True }

main :: IO ()
main = print bad
