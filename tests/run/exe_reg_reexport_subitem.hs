{-# LANGUAGE TypeFamilies #-}
-- Regression: importing sub-items via `C(m)` / `C(..)` / `T(MkT, fld)` / `T(..)`
-- when the exporting module exported the parent and its children as separate
-- top-level export items (directly or transitively via `module X`).
module Main where

import ReDirect (C(m1, Assoc), T(MkT, fld))
import qualified ReMod as RM (C(..), T(..))

useAssoc :: Assoc T -> Int
useAssoc x = x + 10

main :: IO ()
main = do
  let v = MkT 20
  print (m1 v)
  print (RM.m2 v)
  print (fld v)
  print (RM.fld (RM.MkT 7))
  print (useAssoc (RM.m2 v))
