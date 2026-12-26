{-# LANGUAGE StandaloneKindSignatures #-}
module Main where
import Data.Kind
type T :: Type -> Type -> Type
data T a = T a
main :: IO ()
main = pure ()
