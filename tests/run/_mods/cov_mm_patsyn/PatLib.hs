{-# LANGUAGE PatternSynonyms, ViewPatterns #-}
module PatLib (
  Box(MkBox, Single, PairSum, fstVal, sndVal),
  pattern Positive,
  pattern RevPair
) where

data Box = MkBox Int Int deriving (Eq, Show)

pattern Single :: Int -> Box
pattern Single n = MkBox n 0

pattern PairSum :: Int -> Int -> Box
pattern PairSum { fstVal, sndVal } = MkBox fstVal sndVal

pattern Positive :: Int -> Int
pattern Positive n <- ((\x -> if x > 0 then Just x else Nothing) -> Just n)

pattern RevPair :: Int -> Int -> (Int, Int)
pattern RevPair a b <- (b, a)
  where
    RevPair a b = (b, a)
