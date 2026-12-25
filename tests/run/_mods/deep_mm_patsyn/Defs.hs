{-# LANGUAGE PatternSynonyms, TypeFamilies, ViewPatterns #-}
module Defs
  ( Range
  , mkRange
  , pattern Span
  , Container (..)
  , Bucket (..)
  ) where

data Range = RawRange Int Int deriving (Eq, Show)

mkRange :: Int -> Int -> Range
mkRange a b = if a <= b then RawRange a b else RawRange b a

pattern Span :: Int -> Int -> Range
pattern Span lo hi <- RawRange lo hi
  where
    Span lo hi = mkRange lo hi

{-# COMPLETE Span #-}

class Container k where
  type Elem k
  data Bucket k
  mkBucket   :: [Elem k] -> Bucket k
  bucketSize :: Bucket k -> Int

instance Container Int where
  type Elem Int = Int
  data Bucket Int = IntBucket Int [Int] deriving (Eq, Show)
  mkBucket xs = IntBucket (length xs) xs
  bucketSize (IntBucket n _) = n

instance Container String where
  type Elem String = Char
  data Bucket String = CharBucket String deriving (Eq, Show)
  mkBucket = CharBucket
  bucketSize (CharBucket s) = length s
