{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-- Regression test for dataframe-learn `DataFrame.Synthesis.piecewiseCandidates`:
-- In an unannotated guarded binding whose first guard introduces a GADT equality
-- (`| Just Refl <- testEquality ...`) and whose `| otherwise` branch returns the
-- unrefined polymorphic type `[Box a]`, the non-GADT guard must determine the
-- outer result metavariable rather than letting the GADT branch bind it to `[Box Int]`.
module Main where

import Data.Type.Equality ((:~:) (..), testEquality)
import Type.Reflection (Typeable, typeRep)

data Box a = Box a deriving (Show)

mkBoxes :: forall a. Typeable a => [Box a] -> [Box a]
mkBoxes raw = entries
  where
    entries
      | Just Refl <- testEquality (typeRep @a) (typeRep @Int) =
          let extra = [Box (99 :: Int)]
           in raw ++ extra
      | otherwise = raw

main :: IO ()
main = do
  print (mkBoxes [Box (1 :: Int), Box 2])
  print (mkBoxes [Box "hi"])
