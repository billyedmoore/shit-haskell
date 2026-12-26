{-# LANGUAGE KindSignatures, TypeFamilies #-}
module Main where
import Data.Kind (Type)
type family TF (f :: Type -> Type) :: Type
type instance TF Int = Bool
main :: IO ()
main = pure ()
