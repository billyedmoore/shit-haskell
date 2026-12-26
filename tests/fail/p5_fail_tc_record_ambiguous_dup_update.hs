{-# LANGUAGE DuplicateRecordFields #-}
module Main where

data R1 = R1 { fld :: Int }
data R2 = R2 { fld :: Int }

bad x = x { fld = 1 }

main :: IO ()
main = pure ()
