{-# LANGUAGE GADTs, TypeOperators, PolyKinds #-}
module Main where
import Data.Type.Equality

data Tag a where
  TInt  :: Tag Int
  TBool :: Tag Bool

instance TestEquality Tag where
  testEquality TInt  TInt  = Just Refl
  testEquality TBool TBool = Just Refl
  testEquality _     _     = Nothing

main :: IO ()
main = do
  let eq1 = Refl :: Int :~: Int
      eq2 = trans (sym eq1) eq1
  print (castWith eq2 (42 :: Int))
  print (gcastWith eq1 (100 :: Int))
  print (case testEquality TInt TInt of Just Refl -> "same"; Nothing -> "diff")
  print (case testEquality TInt TBool of Just Refl -> "same"; Nothing -> "diff")
  let heq = HRefl :: Int :~~: Int
  print (case heq of HRefl -> "hrefl")
