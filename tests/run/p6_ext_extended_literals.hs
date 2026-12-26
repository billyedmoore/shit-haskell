{-# LANGUAGE ExtendedLiterals, MagicHash #-}
module Main where
import GHC.Exts

main :: IO ()
main = do
  let a = I# (int8ToInt# (-42#Int8))
      b = W# (word16ToWord# 0x1234#Word16)
      c = I# (int32ToInt# 100000#Int32)
      d = W# (word64ToWord# 0x0102030405#Word64)
  print (a, b, c, d)
