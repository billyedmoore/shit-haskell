{-# LANGUAGE DuplicateRecordFields, NoDisambiguateRecordFields #-}
module Main where
data A = A { fld :: Int }
data B = B { fld :: Int }
mk :: A
mk = A { fld = 1 }
main :: IO ()
main = pure ()
