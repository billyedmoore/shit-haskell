{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO (IO(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr(..))

main :: IO ()
main = do
  -- 1. Test static Addr# literal + plusAddr# + index*OffAddr# + Char/WideChar
  let s = "Hello,\x00\xffWorld!12345678"#
  print (C# (indexCharOffAddr# s 0#), C# (indexCharOffAddr# s 5#), C# (indexCharOffAddr# (plusAddr# s 8#) 0#))
  print (W# (word8ToWord# (indexWord8OffAddr# s 6#)), W# (word8ToWord# (indexWord8OffAddr# s 7#)))
  print (I# (int8ToInt# (indexInt8OffAddr# s 7#)))

  -- 2. Test malloc'd raw pointer (base == 0): read/write/plusAddr/touch for all widths + WideChar
  allocaBytes 64 $ \ptr@(Ptr p) -> do
    IO $ \s0 ->
      let s1 = writeWord8OffAddr# p 0# (wordToWord8# 0xAB##) s0
          s2 = writeInt8OffAddr# p 1# (intToInt8# (-5#)) s1
          s3 = writeWord16OffAddr# p 1# (wordToWord16# 0xBEEF##) s2
          s4 = writeInt16OffAddr# p 2# (intToInt16# (-12345#)) s3
          s5 = writeWord32OffAddr# p 2# (wordToWord32# 0xDEADBEEF##) s4
          s6 = writeInt32OffAddr# p 3# (intToInt32# (-123456789#)) s5
          s7 = writeCharOffAddr# p 16# 'Z'# s6
          s8 = writeWideCharOffAddr# p 5# '\x1F600'# s7
          p2 = plusAddr# p 24#
          s9 = writeIntOffAddr# p2 0# (-987654321012345#) s8
          s10 = writeWordOffAddr# p2 1# 0xCAFEBABE12345678## s9
          s11 = writeWord8OffAddrAsInt32# p 40# (intToInt32# (-42#)) s10
          s12 = writeWord8OffAddrAsWideChar# p 44# '\x03BB'# s11
          s13 = touch# ptr s12
      in (# s13, () #)
    res <- IO $ \s0 ->
      case readWord8OffAddr# p 0# s0 of { (# s1, w8 #) ->
      case readInt8OffAddr# p 1# s1 of { (# s2, i8 #) ->
      case readWord16OffAddr# p 1# s2 of { (# s3, w16 #) ->
      case readInt16OffAddr# p 2# s3 of { (# s4, i16 #) ->
      case readWord32OffAddr# p 2# s4 of { (# s5, w32 #) ->
      case readInt32OffAddr# p 3# s5 of { (# s6, i32 #) ->
      case readCharOffAddr# p 16# s6 of { (# s7, c1 #) ->
      case readWideCharOffAddr# p 5# s7 of { (# s8, c2 #) ->
      let p2 = plusAddr# p 24# in
      case readIntOffAddr# p2 0# s8 of { (# s9, i64 #) ->
      case readWordOffAddr# p2 1# s9 of { (# s10, w64 #) ->
      case readWord8OffAddrAsInt32# p 40# s10 of { (# s11, ua_i32 #) ->
      case readWord8OffAddrAsWideChar# p 44# s11 of { (# s12, ua_wc #) ->
      (# s12, (W# (word8ToWord# w8), I# (int8ToInt# i8), W# (word16ToWord# w16), I# (int16ToInt# i16),
               W# (word32ToWord# w32), I# (int32ToInt# i32), C# c1, C# c2, I# i64, W# w64,
               I# (int32ToInt# ua_i32), C# ua_wc) #)
      }}}}}}}}}}}}
    print res

  -- 3. Test pinned ByteArray# Addr# (base != 0) + plusAddr# loop (triggers GC!)
  IO (\s0 ->
    case newPinnedByteArray# 64# s0 of { (# s1, mba #) ->
    let p = mutableByteArrayContents# mba
        go i s
          | isTrue# (i >=# 64#) = (# touch# mba s, () #)
          | otherwise =
              let p' = plusAddr# p i
                  s' = writeWord8OffAddr# p' 0# (wordToWord8# (int2Word# (i *# 3# +# 1#))) s
              in go (i +# 1#) s'
    in case go 0# s1 of { (# s2, () #) ->
    let sumGo i acc s
          | isTrue# (i >=# 64#) = (# touch# mba s, I# acc #)
          | otherwise =
              case readWord8OffAddr# (plusAddr# p i) 0# s of { (# s', b #) ->
                sumGo (i +# 1#) (acc +# word2Int# (word8ToWord# b)) s'
              }
    in sumGo 0# 0# s2 }}) >>= print

  -- 4. Sized integer narrowing edge cases (sign & zero extension)
  let vals = [0, 1, 127, 128, 255, 256, 32767, 32768, 65535, 2147483647, -1, -128, -129, -32768, -2147483648] :: [Int]
  print [ (I# (int8ToInt# (intToInt8# x)), I# (int16ToInt# (intToInt16# x)), I# (int32ToInt# (intToInt32# x)),
           W# (word8ToWord# (wordToWord8# (int2Word# x))), W# (word16ToWord# (wordToWord16# (int2Word# x))),
           W# (word32ToWord# (wordToWord32# (int2Word# x))))
        | I# x <- vals ]
