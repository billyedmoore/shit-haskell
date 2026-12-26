{-# LANGUAGE DeriveAnyClass, DerivingStrategies, DerivingVia, GeneralizedNewtypeDeriving #-}
module Main where
import Data.Monoid (Sum(..))

class TagName a where
  tagName :: a -> String
  tagName _ = "default-tag"

newtype Score = Score Int
  deriving stock (Show)
  deriving newtype (Eq, Ord, Num)
  deriving anyclass (TagName)
  deriving (Semigroup, Monoid) via (Sum Int)

main :: IO ()
main = do
  let s = Score 10 <> Score 25
  print (s, s + Score 5, s == Score 35, tagName s)
