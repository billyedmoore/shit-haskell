{-# LANGUAGE MagicHash, UnboxedTuples, UnliftedFFITypes #-}
module Main where

import Foreign.C.Types
import GHC.Exts
import GHC.IO (IO(..))

foreign import ccall unsafe "memset"
  c_memset :: MutableByteArray# RealWorld -> CInt -> CSize -> IO (Ptr ())

foreign import ccall unsafe "memcmp"
  c_memcmp :: ByteArray# -> ByteArray# -> CSize -> IO CInt

main :: IO ()
main = do
  r <- IO $ \s0 ->
    case newPinnedByteArray# 8# s0 of
      (# s1, mba1 #) ->
        case newPinnedByteArray# 8# s1 of
          (# s2, mba2 #) ->
            case unIO (c_memset mba1 65 8) s2 of
              (# s3, _ #) ->
                case unIO (c_memset mba2 65 8) s3 of
                  (# s4, _ #) ->
                    case unsafeFreezeByteArray# mba1 s4 of
                      (# s5, ba1 #) ->
                        case unsafeFreezeByteArray# mba2 s5 of
                          (# s6, ba2 #) ->
                            case unIO (c_memcmp ba1 ba2 8) s6 of
                              (# s7, cmp #) ->
                                let b0 = C# (indexCharArray# ba1 0#)
                                    b7 = C# (indexCharArray# ba1 7#)
                                in (# s7, (cmp, b0, b7) #)
  print r
  where
    unIO (IO f) = f
