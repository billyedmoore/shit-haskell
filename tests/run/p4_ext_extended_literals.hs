{-# LANGUAGE ExtendedLiterals, MagicHash #-}
module Main where
import GHC.Exts
import GHC.Int (Int8(..), Int16(..), Int32(..), Int64(..))
import GHC.Word (Word8(..), Word16(..), Word32(..), Word64(..))

main :: IO ()
main = do
  let a = I8# 42#Int8
      b = W8# 255#Word8
      c = I16# (-1000#Int16)
      d = W16# 65535#Word16
      e = I32# 100000#Int32
      f = W32# 0xFF#Word32
      g = I64# 1234567890123#Int64
      h = W64# 0b1010#Word64
  print (a, b, c, d, e, f, g, h)
