{-# LANGUAGE DeriveFoldable #-}
module Main where
data Contra a = Contra (a -> Int) deriving Foldable
main :: IO ()
main = pure ()
