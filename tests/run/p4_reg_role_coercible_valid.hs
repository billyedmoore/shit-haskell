{-# LANGUAGE RoleAnnotations, ScopedTypeVariables #-}
module Main where

import Data.Coerce (coerce)
import qualified Data.Map.Strict as M

newtype Score = Score Int deriving (Eq, Ord, Show)
newtype Label = Label String deriving (Eq, Ord, Show)

type role RepWrap representational
data RepWrap a = RepWrap a a deriving (Eq, Show)

type role PhantTag phantom
data PhantTag a = PhantTag Int String deriving (Eq, Show)

type role PairBox representational phantom
data PairBox a b = PairBox a Int deriving (Eq, Show)

main :: IO ()
main = do
  let s = Score 42
      rawInt = coerce s :: Int
      s2 = coerce rawInt :: Score
      rw = RepWrap (Score 10) (Score 20)
      rwInts = coerce rw :: RepWrap Int
      pt = PhantTag 7 "meta" :: PhantTag Score
      ptBool = coerce pt :: PhantTag Bool
      pb = PairBox (Label "hi") 99 :: PairBox Label Int
      pb2 = coerce pb :: PairBox String Double
      mScores = M.fromList [(1 :: Int, Score 100), (2, Score 200)]
      mInts = coerce mScores :: M.Map Int Int
      nested = M.fromList [("a", RepWrap (Score 1) (Score 2))]
      nestedUnwrapped = coerce nested :: M.Map String (RepWrap Int)
  print (s, rawInt, s2)
  print (rw, rwInts)
  print (pt, ptBool)
  print (pb, pb2)
  print (M.toList mInts)
  print (M.toList nestedUnwrapped)
