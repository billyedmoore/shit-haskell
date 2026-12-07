{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module Main where

import GHC.Exts
import GHC.IO (IO (..))

data Box = Box Int deriving (Show)

main :: IO ()
main = do
  let b1 = Box 10
      b2 = Box 20
      b3 = Box 30
  res <- IO $ \s0 ->
    case newMutVar# b1 s0 of
      (# s1, mv #) ->
        case casMutVar# mv b1 b2 s1 of
          (# s2, f1, v1 #) ->
            case casMutVar# mv b1 b3 s2 of
              (# s3, f2, v2 #) ->
                case casMutVar# mv b2 b3 s3 of
                  (# s4, f3, v3 #) ->
                    (# s4, [(I# f1, v1), (I# f2, v2), (I# f3, v3)] #)
  print res
