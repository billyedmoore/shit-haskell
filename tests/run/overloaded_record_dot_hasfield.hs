{-# LANGUAGE OverloadedRecordDot, DuplicateRecordFields, NoFieldSelectors, DataKinds, MultiParamTypeClasses, FlexibleInstances #-}
module Main where

import GHC.Records (HasField(..))

-- Minimized from vcr-0.1.0 src/VCR.hs:
-- OverloadedRecordDot + DuplicateRecordFields + NoFieldSelectors + HasField
-- (data, newtype, multi-constructor, manual instance) + disambiguated record update.

data Foo = Foo { modified :: Bool, name :: String, fooOnly :: Int }
data Bar = Bar { modified :: Bool, name :: String, barOnly :: Int }

newtype Wrap = Wrap { inner :: Foo }

data Choice
  = C1 { tag :: Int, extra :: String }
  | C2 { tag :: Int }

instance HasField "virtual" Foo Int where
  getField f = f.fooOnly * 10

main :: IO ()
main = do
  let f = Foo { modified = False, name = "alpha", fooOnly = 3 }
      b = Bar { modified = True, name = "beta", barOnly = 9 }
      w = Wrap { inner = f }
      f' = f { modified = True, fooOnly = 7 }
  print (f.modified, f.name, f.fooOnly, f.virtual)
  print (b.modified, b.name, b.barOnly)
  print ((.inner.name) w, (.inner.fooOnly) w)
  print (f'.modified, f'.fooOnly)
  print (map (.tag) [C1 1 "hi", C2 2])
