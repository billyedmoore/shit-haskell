{-# LANGUAGE TemplateHaskell, GADTs, DerivingStrategies, DerivingVia,
             GeneralizedNewtypeDeriving, StandaloneDeriving, TypeFamilies,
             FunctionalDependencies, FlexibleInstances, MultiParamTypeClasses #-}
-- Declaration quotations ([d| ... |]) covering bindings, types, records, GADTs,
-- deriving strategies, classes, instances, type families, fixities, lifting, and nested splices.
module Main where

import Data.Monoid (Sum(..))
import DeclQuotes

data Marker = Marker
data ShowMe = ShowMe Int

$(mkEmpty)
$(mkFuncs 7)
$(mkTypes)
$(mkGadt)
$(mkClassAndInst ''Marker)
$(mkFamilies)
$(mkStandaloneDeriv ''ShowMe)
$(mkWithInnerSplices 100)

main :: IO ()
main = do
  print (addDelta 35)
  print (classify (-3), classify 0, classify 9)
  print (firstVal, secondVal)
  let b1 = Box "hi" 1
      b2 = bumpTag (mapBox length b1)
      bp :: BoxPair Int
      bp = (b2, b2)
  print bp
  print (Score 10 + Score 32)
  print (Tally 4 <> Tally 5 <> mempty)
  print ((1 :*: 2) <+> (3 :*: 4))
  print (evalExpr (If (LitBool True) (Add (LitInt 20) (LitInt 22)) (LitInt 0)))
  print (describe (5 :: Int), describe Marker)
  print (extract ([10, 20] :: [Int]), extract ([] :: [Int]))
  print (firstElem [99, 100 :: Int], openInt)
  print (ShowMe 123)
  print (splicedFn (10, 20))
