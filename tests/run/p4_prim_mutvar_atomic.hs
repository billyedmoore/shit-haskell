{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))

main :: IO ()
main = do
  r1 <- IO $ \s0 ->
    case newMutVar# (10 :: Int) s0 of
      (# s1, mv #) ->
        case atomicModifyMutVar_# mv (\n -> n + 5) s1 of
          (# s2, old1, new1 #) ->
            case atomicSwapMutVar# mv 99 s2 of
              (# s3, old2 #) ->
                case readMutVar# mv s3 of
                  (# s4, cur #) -> (# s4, (old1, new1, old2, cur) #)
  print r1
  r2 <- IO $ \s0 ->
    case newByteArray# 16# s0 of
      (# s1, mba #) ->
        let s2 = writeInt64Array# mba 0# (intToInt64# 42#) s1
        in case casInt64Array# mba 0# (intToInt64# 42#) (intToInt64# 77#) s2 of
             (# s3, prev1 #) ->
               case casInt64Array# mba 0# (intToInt64# 42#) (intToInt64# 88#) s3 of
                 (# s4, prev2 #) ->
                   case readInt64Array# mba 0# s4 of
                     (# s5, fin #) ->
                       (# s5, (I# (int64ToInt# prev1), I# (int64ToInt# prev2), I# (int64ToInt# fin)) #)
  print r2
