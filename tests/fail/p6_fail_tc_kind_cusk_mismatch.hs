{-# LANGUAGE KindSignatures #-}
module Main where
import Data.Kind
data T (a :: Type -> Type) = T a
main :: IO ()
main = pure ()
