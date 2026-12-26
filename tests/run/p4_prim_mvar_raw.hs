{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))

main :: IO ()
main = do
  res <- IO $ \s0 ->
    case newMVar# s0 of
      (# s1, mv #) ->
        case isEmptyMVar# mv s1 of
          (# s2, e0 #) ->
            case tryTakeMVar# mv s2 of
              (# s3, tt0, _ #) ->
                case tryReadMVar# mv s3 of
                  (# s4, tr0, _ #) ->
                    case tryPutMVar# mv (42 :: Int) s4 of
                      (# s5, tp1 #) ->
                        case tryPutMVar# mv 99 s5 of
                          (# s6, tp2 #) ->
                            case isEmptyMVar# mv s6 of
                              (# s7, e1 #) ->
                                case readMVar# mv s7 of
                                  (# s8, rv1 #) ->
                                    case tryReadMVar# mv s8 of
                                      (# s9, tr1, rv2 #) ->
                                        case takeMVar# mv s9 of
                                          (# s10, tv1 #) ->
                                            let s11 = putMVar# mv 77 s10
                                            in case tryTakeMVar# mv s11 of
                                                 (# s12, tt1, tv2 #) ->
                                                   (# s12
                                                    , ( I# e0, I# tt0, I# tr0
                                                      , I# tp1, I# tp2, I# e1
                                                      , rv1, I# tr1, rv2
                                                      , tv1, I# tt1, tv2
                                                      ) #)
  print res
