{-# LANGUAGE BangPatterns, TypeFamilies, PatternSynonyms, FlexibleInstances #-}
module P5Base
  ( Elem
  , Box(..)
  , Tag(..)
  , pattern P5Pair
  , fastDouble
  , specSum
  , rewriteId
  ) where

type family Elem a
data family Box a

class Tag a where
  tagOf :: a -> String

data PairWrap a b = PairWrap a b deriving (Eq, Show)

pattern P5Pair :: a -> b -> PairWrap a b
pattern P5Pair x y = PairWrap x y
{-# COMPLETE P5Pair #-}

{-# INLINE fastDouble #-}
fastDouble :: Int -> Int
fastDouble x = x + x

{-# INLINABLE specSum #-}
specSum :: Num a => [a] -> a
specSum = go 0
  where
    go !acc []     = acc
    go !acc (x:xs) = go (acc + x) xs
{-# SPECIALIZE specSum :: [Int] -> Int #-}

{-# NOINLINE rewriteId #-}
rewriteId :: Int -> Int
rewriteId x = x + 1

{-# RULES "rewriteId/zero" rewriteId 0 = 1 #-}
