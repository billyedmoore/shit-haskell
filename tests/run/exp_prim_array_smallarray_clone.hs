{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO (IO(..))

main :: IO ()
main = do
  res <- IO $ \s0 ->
    case newSmallArray# 4# (0 :: Int) s0 of
      (# s1, ma #) ->
        case writeSmallArray# ma 0# 10 s1 of
          s2 -> case writeSmallArray# ma 1# 20 s2 of
            s3 -> case writeSmallArray# ma 2# 30 s3 of
              s4 -> case writeSmallArray# ma 3# 40 s4 of
                s5 -> case cloneSmallMutableArray# ma 1# 3# s5 of
                  (# s6, ma2 #) ->
                    case writeSmallArray# ma2 0# 99 s6 of
                      s7 -> case unsafeFreezeSmallArray# ma s7 of
                        (# s8, a1 #) -> case unsafeFreezeSmallArray# ma2 s8 of
                          (# s9, a2 #) ->
                            let xs1 = [case indexSmallArray# a1 i of (# v #) -> v | I# i <- [0..3]]
                                xs2 = [case indexSmallArray# a2 i of (# v #) -> v | I# i <- [0..2]]
                            in (# s9, (xs1, xs2) #)
  print res
