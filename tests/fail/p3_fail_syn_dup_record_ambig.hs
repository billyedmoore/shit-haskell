{-# LANGUAGE DuplicateRecordFields #-}
module Main where

data A = A { tag :: Int }
data B = B { tag :: String }

-- Ambiguous record update: neither A nor B is fixed by context.
badUpd r = r { tag = 1 }

main :: IO ()
main = print (badUpd (A 0))
