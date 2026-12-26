{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable #-}
module Main where
data Contra a = Contra (a -> Int) deriving (Functor, Foldable, Traversable)
main :: IO ()
main = pure ()
