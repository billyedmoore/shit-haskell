{-# LANGUAGE TypeApplications #-}
module Main where

import Data.Dynamic
import Data.Typeable

main :: IO ()
main = do
  let dInt = toDyn (41 :: Int)
      dFn  = toDyn ((+ 1) :: Int -> Int)
      dStr = toDyn ("hi" :: String)
      applied = dynApply dFn dInt >>= fromDynamic @Int
      badApply = dynApply dFn dStr >>= fromDynamic @Int
      c1 = cast (99 :: Int) :: Maybe Int
      c2 = cast (99 :: Int) :: Maybe Bool
      e1 = case eqT @Int @Int of Just Refl -> True; Nothing -> False
      e2 = case eqT @Int @Bool of Just Refl -> True; Nothing -> False
  print (fromDynamic @Int dInt, fromDyn dStr (0 :: Int), applied, badApply, c1, c2, e1, e2, show (dynTypeRep dInt))
