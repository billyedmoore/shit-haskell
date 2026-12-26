{-# OPTIONS_GHC -Werror=missing-fields #-}
module Main where
data Rec = Rec { rX :: !Int, rY :: !Bool } deriving Show
bad :: Rec
bad = Rec { rX = 1 }
main :: IO ()
main = print bad
