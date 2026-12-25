{-# LANGUAGE DerivingStrategies, DeriveGeneric, DeriveAnyClass, DeriveFunctor, DeriveFoldable, DeriveTraversable, GeneralizedNewtypeDeriving, StandaloneDeriving #-}
module Main where

import GHC.Generics (Generic)

class Tag a where
  tagOf :: a -> Int
  tagOf _ = 7

class HasVal a where
  valOf :: a -> Int
  valOf _ = 99

instance HasVal Int where
  valOf x = x + 100

data Rec a = Rec Int a
  deriving stock (Eq, Show, Generic, Functor, Foldable, Traversable)
  deriving anyclass (Tag)

-- Unannotated deriving on newtype with both DeriveAnyClass and GeneralizedNewtypeDeriving:
-- non-stock classes (Tag, HasVal) default to DeriveAnyClass rather than GND,
-- while stock classes (Eq, Ord, Show, Enum) continue to derive normally.
newtype W = W Int
  deriving (Tag, HasVal, Eq, Ord, Show, Enum)

newtype SW = SW Int
  deriving (Eq, Show)

deriving instance Tag SW
deriving instance HasVal SW

main :: IO ()
main = do
  print (fmap (+ (1 :: Int)) (Rec 2 3), tagOf (Rec 1 True))
  print (tagOf (W 1), valOf (W 5), W 2 == W 2, fromEnum (W 4))
  print (tagOf (SW 1), valOf (SW 5))
