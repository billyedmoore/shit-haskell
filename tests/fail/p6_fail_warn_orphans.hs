module Main where
import P6Orph
instance MyC MyT where myc _ = 1
main :: IO ()
main = print (myc MyT)
