{-# LANGUAGE NoFieldSelectors #-}
module Main where

data User = User { uid :: Int }

bad :: User -> Int
bad u = uid u

main :: IO ()
main = print (bad (User 1))
