{-# LANGUAGE AllowAmbiguousTypes, DataKinds, FunctionalDependencies, OverloadedRecordDot, OverloadedRecordUpdate, RebindableSyntax, TypeApplications #-}
module Main where
import Prelude
import GHC.Records (HasField(..))
import GHC.TypeLits (Symbol)

class SetField (x :: Symbol) r a | x r -> a where
  setField :: r -> a -> r

data Inner = Inner { val :: Int } deriving (Show)
data Outer = Outer { inner :: Inner, label :: String } deriving (Show)

instance SetField "val" Inner Int where
  setField _ v = Inner (v + 100)

instance SetField "inner" Outer Inner where
  setField (Outer _ l) i = Outer i l

instance SetField "label" Outer String where
  setField (Outer i _) s = Outer i ("set:" ++ s)

-- Custom setField instances transform updated values, proving OverloadedRecordUpdate
-- dispatches to setField rather than built-in record update.
main :: IO ()
main = do
  let o0 = Outer (Inner 10) "a"
      o1 = o0 { label = "b", inner = o0.inner { val = 99 } }
      o2 = o0 { inner.val = 5, label = "c" }
  print (o0.inner.val, o0.label)
  print (o1.inner.val, o1.label)
  print (o2.inner.val, o2.label)
