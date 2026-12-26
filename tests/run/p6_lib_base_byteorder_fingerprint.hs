{-# LANGUAGE MagicHash #-}
module Main where
import GHC.ByteOrder
import GHC.Exts
import GHC.Fingerprint
import GHC.Integer.Logarithms

main :: IO ()
main = do
  print (targetByteOrder == LittleEndian || targetByteOrder == BigEndian)
  let f1 = fingerprintString "hello"
      f2 = fingerprintString "hello"
      f3 = fingerprintString "world"
  print (f1 == f2, f1 /= f3, f1 /= fingerprint0)
  print (fingerprintFingerprints [f1, f3] == fingerprintFingerprints [f2, f3])
  print (I# (integerLog2# (1024 :: Integer)), I# (integerLog2# (1023 :: Integer)))
  print (I# (integerLog2# ((1 :: Integer) * 2 ^ (100 :: Int))))
  print (I# (wordLog2# 1##), I# (wordLog2# 256##), I# (wordLog2# 255##))
