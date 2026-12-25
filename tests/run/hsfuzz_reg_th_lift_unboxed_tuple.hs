{-# LANGUAGE TemplateHaskell, KindSignatures, PolyKinds, UnboxedTuples, FlexibleInstances #-}
module Main where

import Language.Haskell.TH.Syntax (Lift (..))

data P (a :: k) = P

-- Boxed and unboxed tuple instances in the same class must not collide or produce
-- duplicate Core Lint top-level bindings (and boxed lookups must resolve to boxed instances).
class TupleKindTag (a :: k) where
  tupleTag :: P a -> String

instance TupleKindTag () where
  tupleTag _ = "boxed-0"

instance TupleKindTag (# #) where
  tupleTag _ = "unboxed-0"

instance TupleKindTag (Int, Bool) where
  tupleTag _ = "boxed-2"

instance TupleKindTag (# Int, Bool #) where
  tupleTag _ = "unboxed-2"

main :: IO ()
main = do
  putStrLn (tupleTag (P :: P ()))
  putStrLn (tupleTag (P :: P (Int, Bool)))
  print ($(lift ()) :: ())
  print ($(lift (10 :: Int, True)) :: (Int, Bool))
  print ($$(liftTyped ("th-lift", [1, 2, 3 :: Int])) :: (String, [Int]))
