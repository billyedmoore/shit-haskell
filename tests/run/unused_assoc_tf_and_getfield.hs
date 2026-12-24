{-# LANGUAGE TypeFamilies, DataKinds, TypeApplications #-}
module Main (main) where

import GHC.Records (getField)

class C a where
  type AssocT a
  c :: a -> Int

instance C Int where
  type AssocT Int = Bool
  c _ = 42

data R = R { foo :: Int }

main :: IO ()
main = print (c (1 :: Int), getField @"foo" (R 7))
