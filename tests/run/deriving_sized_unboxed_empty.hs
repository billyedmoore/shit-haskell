{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE EmptyDataDeriving #-}
{-# LANGUAGE MagicHash #-}

module Main where

import GHC.Exts

data Sized = Sized Int8# Int16# Int32# Word8# Word16# Word32#
  deriving (Eq, Ord)

data Empty a
  deriving (Eq, Ord, Show, Functor, Foldable, Traversable)

mkSized :: Int -> Int -> Int -> Word -> Word -> Word -> Sized
mkSized (I# a) (I# b) (I# c) (W# d) (W# e) (W# f) =
  Sized (intToInt8# a) (intToInt16# b) (intToInt32# c) (wordToWord8# d) (wordToWord16# e) (wordToWord32# f)

main :: IO ()
main = do
  let x = mkSized (-5) 100 1000 1 2 3
      y = mkSized (-5) 100 1000 1 2 4
      z = mkSized (-5) 100 1000 1 2 3
  print (x == z, x == y, compare x y, compare y x, compare x z)
  let _f :: Empty Int -> Empty Bool
      _f = fmap (== 0)
      _s :: Empty Int -> String
      _s = show
      _t :: Empty Int -> Maybe (Empty Bool)
      _t = traverse (Just . (== 0))
  putStrLn "empty-ok"
