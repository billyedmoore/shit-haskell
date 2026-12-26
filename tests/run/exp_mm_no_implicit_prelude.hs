{-# LANGUAGE NoImplicitPrelude #-}
module Main where
import qualified Prelude as P

data MyBool = T | F
myNot :: MyBool -> MyBool
myNot T = F
myNot F = T

toStr :: MyBool -> P.String
toStr T = "T"
toStr F = "F"

main :: P.IO ()
main = P.putStrLn (toStr (myNot F) P.++ ":" P.++ toStr (myNot T))
