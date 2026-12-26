{-# LANGUAGE DataKinds, DisambiguateRecordFields, DuplicateRecordFields, FlexibleContexts, NoFieldSelectors, OverloadedLabels, OverloadedRecordDot, RecordWildCards, ScopedTypeVariables, TypeApplications, TypeOperators #-}
module Main where
import GHC.OverloadedLabels (IsLabel(..))
import GHC.Records (HasField(..))
import GHC.TypeLits (Symbol)

data Point = Point { x :: Int, y :: Int } deriving (Show)
data Vec3  = Vec3  { x :: Int, y :: Int, z :: Int } deriving (Show)

newtype FieldSel (s :: Symbol) = FieldSel ()

instance (s ~ t) => IsLabel s (FieldSel t) where
  fromLabel = FieldSel ()

proj :: forall s r a. HasField s r a => FieldSel s -> r -> a
proj _ = getField @s

sumXY :: (HasField "x" r Int, HasField "y" r Int) => r -> Int
sumXY r = r.x + r.y

mkPoint :: Int -> Int -> Point
mkPoint x y = Point { .. }

main :: IO ()
main = do
  let p = mkPoint 3 4
      v = Vec3 { x = 10, y = 20, z = 30 }
  print (sumXY p, sumXY v)
  print (proj #x p, proj #y v, proj #z v)
  let Point { x = px, .. } = p
  print (px, y)
