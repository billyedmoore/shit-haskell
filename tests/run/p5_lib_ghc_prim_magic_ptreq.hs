{-# LANGUAGE MagicHash, AllowAmbiguousTypes, ScopedTypeVariables, TypeApplications #-}
module Main (main) where

import GHC.CString (unpackCString#, unpackCStringUtf8#, unpackFoldrCString#, unpackAppendCString#)
import GHC.Exts (Int(..), isTrue#)
import GHC.Magic (inline, noinline, lazy, oneShot)
import GHC.Magic.Dict (withDict)
import GHC.Prim.PtrEq (reallyUnsafePtrEquality)

class Tag a where
  tagVal :: Int

showTag :: forall a. Tag a => Int
showTag = tagVal @a

main :: IO ()
main = do
  -- GHC.CString
  print (unpackCString# "hello-cstring"#)
  print (unpackCStringUtf8# "caf\xc3\xa9-\xce\xbb"#)
  print (unpackAppendCString# "foo-"# "bar")
  print (unpackFoldrCString# "abc"# (\c acc -> c : '-' : acc) "!")

  -- GHC.Magic
  let f = oneShot (\x -> x + (1 :: Int))
  print (inline f 10, noinline f 20, lazy (30 :: Int))

  -- GHC.Magic.Dict.withDict
  let d = withDict @(Tag Int) (777 :: Int) (showTag @Int)
  print d

  -- GHC.Prim.PtrEq.reallyUnsafePtrEquality (same reference MUST be 1#)
  let xs = [1, 2, 3 :: Int]
  print (isTrue# (reallyUnsafePtrEquality xs xs))
