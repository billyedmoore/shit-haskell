{-# LANGUAGE KindSignatures #-}
module EvenMod where
import Data.Kind (Type)
data EvenList (a :: Type)
isEvenLen :: EvenList a -> Bool
sumEven :: Num a => EvenList a -> a
