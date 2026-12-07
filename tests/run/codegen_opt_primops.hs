{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import Data.Word (Word8)

data BigCon
  = C00 Int | C01 Int | C02 Int | C03 Int | C04 Int | C05 Int | C06 Int | C07 Int
  | C08 Int | C09 Int | C10 Int | C11 Int | C12 Int | C13 Int | C14 Int | C15 Int
  | C16 Int | C17 Int | C18 Int | C19 Int | C20 Int | C21 Int | C22 Int | C23 Int
  | C24 Int | C25 Int | C26 Int | C27 Int | C28 Int | C29 Int | C30 Int | C31 Int
  | C32 Int | C33 Int | C34 Int | C35 Int | C36 Int | C37 Int | C38 Int | C39 Int
  | C40 Int | C41 Int | C42 Int | C43 Int | C44 Int | C45 Int | C46 Int | C47 Int
  | C48 Int | C49 Int | C50 Int | C51 Int | C52 Int | C53 Int | C54 Int | C55 Int
  | C56 Int | C57 Int | C58 Int | C59 Int | C60 Int | C61 Int | C62 Int | C63 Int
  | C64 Int | C65 Int | C66 Int | C67 Int | C68 Int | C69 Int | C70 Int | C71 Int
  | C72 Int | C73 Int | C74 Int | C75 Int | C76 Int | C77 Int | C78 Int | C79 Int

-- >64 local pointer slots: exercises SafeSlots lazy zeroing + GC inside branches.
{-# NOINLINE bigSwitch #-}
bigSwitch :: BigCon -> Int
bigSwitch c = case c of
  C00 x -> x + 0;  C01 x -> x + 1;  C02 x -> x + 2;  C03 x -> x + 3
  C04 x -> x + 4;  C05 x -> x + 5;  C06 x -> x + 6;  C07 x -> x + 7
  C08 x -> x + 8;  C09 x -> x + 9;  C10 x -> x + 10; C11 x -> x + 11
  C12 x -> x + 12; C13 x -> x + 13; C14 x -> x + 14; C15 x -> x + 15
  C16 x -> x + 16; C17 x -> x + 17; C18 x -> x + 18; C19 x -> x + 19
  C20 x -> x + 20; C21 x -> x + 21; C22 x -> x + 22; C23 x -> x + 23
  C24 x -> x + 24; C25 x -> x + 25; C26 x -> x + 26; C27 x -> x + 27
  C28 x -> x + 28; C29 x -> x + 29; C30 x -> x + 30; C31 x -> x + 31
  C32 x -> x + 32; C33 x -> x + 33; C34 x -> x + 34; C35 x -> x + 35
  C36 x -> x + 36; C37 x -> x + 37; C38 x -> x + 38; C39 x -> x + 39
  C40 x -> x + 40; C41 x -> x + 41; C42 x -> x + 42; C43 x -> x + 43
  C44 x -> x + 44; C45 x -> x + 45; C46 x -> x + 46; C47 x -> x + 47
  C48 x -> x + 48; C49 x -> x + 49; C50 x -> x + 50; C51 x -> x + 51
  C52 x -> x + 52; C53 x -> x + 53; C54 x -> x + 54; C55 x -> x + 55
  C56 x -> x + 56; C57 x -> x + 57; C58 x -> x + 58; C59 x -> x + 59
  C60 x -> x + 60; C61 x -> x + 61; C62 x -> x + 62; C63 x -> x + 63
  C64 x -> x + 64; C65 x -> x + 65; C66 x -> x + 66; C67 x -> x + 67
  C68 x -> x + 68; C69 x -> x + 69; C70 x -> x + 70; C71 x -> x + 71
  C72 x -> x + 72; C73 x -> x + 73; C74 x -> x + 74; C75 x -> x + 75
  C76 x -> x + 76; C77 x -> x + 77; C78 x -> x + 78; C79 x -> x + 79

data Enum12 = E0 | E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 | E9 | E10 | E11

{-# NOINLINE enumTag #-}
enumTag :: Enum12 -> Int
enumTag e = case e of
  E0 -> 0; E1 -> 10; E2 -> 20; E3 -> 30; E4 -> 40; E5 -> 50
  E6 -> 60; E7 -> 70; E8 -> 80; E9 -> 90; E10 -> 100; E11 -> 110

{-# NOINLINE apply1 #-}
apply1 :: (Int -> a) -> Int -> a
apply1 f x = f x

{-# NOINLINE apply2 #-}
apply2 :: (Int -> Int -> a) -> Int -> Int -> a
apply2 f x y = f x y

{-# NOINLINE apply3 #-}
apply3 :: (Int -> Int -> Int -> a) -> Int -> Int -> Int -> a
apply3 f x y z = f x y z

{-# NOINLINE add4 #-}
add4 :: Int -> Int -> Int -> Int -> Int
add4 a b c d = a + 2 * b + 3 * c + 4 * d

{-# NOINLINE add1RetFn #-}
add1RetFn :: Int -> (Int -> Int -> Int)
add1RetFn a = \b c -> a * 100 + b * 10 + c

testAddrAndBytes :: IO ()
testAddrAndBytes = IO $ \s0 ->
  case newPinnedByteArray# 32# s0 of
    (# s1, mba #) ->
      case writeWord8Array# mba 0# (wordToWord8# 65##) s1 of
        s2 -> case writeCharArray# mba 1# 'Z'# s2 of
          s3 -> case readWord8Array# mba 0# s3 of
            (# s4, w0 #) -> case readCharArray# mba 1# s4 of
              (# s5, c1 #) -> case unsafeFreezeByteArray# mba s5 of
                (# s6, ba #) ->
                  let p0 = byteArrayContents# ba
                      p4 = plusAddr# p0 4#
                      p0' = plusAddr# p4 (-4#)
                      eq0 = I# (eqAddr# p0 p0')
                      ne0 = I# (neAddr# p0 p4)
                      lt0 = I# (ltAddr# p0 p4)
                      le0 = I# (leAddr# p0 p0')
                      gt0 = I# (gtAddr# p4 p0)
                      ge0 = I# (geAddr# p4 p4)
                      diff = I# (minusAddr# p4 p0)
                      rt = I# (eqAddr# (int2Addr# (addr2Int# p4)) p4)
                      isNull = I# (eqAddr# nullAddr# (int2Addr# 0#))
                      sz = I# (sizeofByteArray# ba)
                  in case readWord8OffAddr# p0 0# s6 of
                    (# s6a, aw0 #) -> case readCharOffAddr# p0 1# s6a of
                      (# s6b, ac1 #) -> case seq# (100 + 23) s6b of
                        (# s7, v #) ->
                          case print (I# (word2Int# (word8ToWord# w0)), C# c1, I# (word2Int# (word8ToWord# aw0)), C# ac1, eq0, ne0, lt0, le0, gt0, ge0, diff, rt, isNull, sz, v) of
                            IO f -> f s7

testArraysAndMutVar :: IO ()
testArraysAndMutVar = IO $ \s0 ->
  case newArray# 4# (10 + 5 :: Int) s0 of
    (# s1, ma #) ->
      case writeArray# ma 2# (100 + 23) s1 of
        s2 -> case readArray# ma 2# s2 of
          (# s3, r2 #) -> case unsafeFreezeArray# ma s3 of
            (# s4, arr #) ->
              let (# v0 #) = indexArray# arr 0#
                  (# v2 #) = indexArray# arr 2#
                  sz = I# (sizeofArray# arr)
              in case newSmallArray# 3# (7 :: Int) s4 of
                (# s5, sma #) -> case writeSmallArray# sma 1# (40 + 2) s5 of
                  s6 -> case readSmallArray# sma 1# s6 of
                    (# s7, sr1 #) -> case unsafeFreezeSmallArray# sma s7 of
                      (# s8, sarr #) ->
                        let (# sv1 #) = indexSmallArray# sarr 1#
                            ssz = I# (sizeofSmallArray# sarr)
                        in case newMutVar# (99 :: Int) s8 of
                          (# s9, mv #) -> case readMutVar# mv s9 of
                            (# s10, m0 #) -> case writeMutVar# mv (m0 + 1) s10 of
                              s11 -> case readMutVar# mv s11 of
                                (# s12, m1 #) ->
                                  case print (r2, v0, v2, sz, sr1, sv1, ssz, m0, m1) of
                                    IO f -> f s12

main :: IO ()
main = do
  testAddrAndBytes
  testArraysAndMutVar
  -- Exercise PAP/under/over-application through hsc_apply_1, hsc_apply_2, hsc_apply
  let p1 = apply1 add4 1
      p2 = apply2 add4 1 2
      p3 = apply3 add4 1 2 3
  print (apply3 p1 2 3 4, apply2 p2 3 4, apply1 p3 4, apply3 add1RetFn 5 6 7)
  -- Exercise large >64-slot constructor switch + constant-result switch
  print (bigSwitch (C00 10), bigSwitch (C79 10), sum (map (bigSwitch . C65) [1..1000]))
  print (map enumTag [E0, E5, E11])
