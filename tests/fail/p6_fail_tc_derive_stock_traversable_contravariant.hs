{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable #-}
module Main where
newtype F a = F (a -> Int) deriving (Functor, Foldable, Traversable)
main :: IO ()
main = pure ()
