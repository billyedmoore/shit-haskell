{-# LANGUAGE MagicHash, UnboxedTuples, ScopedTypeVariables #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import Control.Exception (ArithException, ErrorCall(..), SomeException, evaluate, try, toException)

main :: IO ()
main = do
  -- myThreadId#, labelThread#, threadStatus#, isCurrentThreadBound#, yield#, delay#
  tInfo <- IO $ \s0 ->
    case myThreadId# s0 of
      (# s1, tid #) ->
        case newByteArray# 4# s1 of
          (# s2, mba #) ->
            let s3 = writeCharArray# mba 0# 't'# s2
                s4 = writeCharArray# mba 1# '\0'# s3
            in case unsafeFreezeByteArray# mba s4 of
                 (# s5, ba #) ->
                   let s6 = labelThread# tid ba s5
                       s7 = yield# s6
                       s8 = delay# 1000# s7
                   in case threadStatus# tid s8 of
                        (# s9, st, _cap, _locked #) ->
                          case isCurrentThreadBound# s9 of
                            (# s10, bnd #) ->
                              (# s10, (I# st, I# bnd >= 0) #)
  print tInfo

  -- fork#, forkOn#, killThread#
  fRes <- IO $ \s0 ->
    case newMVar# s0 of
      (# s1, mv1 #) ->
        case newMVar# s1 of
          (# s2, mv2 #) ->
            let child1 s = (# putMVar# mv1 (11 :: Int) s, () #)
                child2 s = (# putMVar# mv2 (22 :: Int) s, () #)
                sleeper s = (# delay# 10000000# s, () #)
            in case fork# child1 s2 of
                 (# s3, _ #) ->
                   case forkOn# 0# child2 s3 of
                     (# s4, _ #) ->
                       case fork# sleeper s4 of
                         (# s5, tidKill #) ->
                           let s6 = killThread# tidKill (toException (ErrorCall "stop")) s5
                           in case takeMVar# mv1 s6 of
                                (# s7, a #) ->
                                  case takeMVar# mv2 s7 of
                                    (# s8, b #) -> (# s8, (a, b) #)
  print fRes

  -- getMaskingState#, maskAsyncExceptions#, maskUninterruptible#, unmaskAsyncExceptions#
  mStates <- IO $ \s0 ->
    case getMaskingState# s0 of
      (# s1, m0 #) ->
        case maskAsyncExceptions# (\s ->
               case getMaskingState# s of
                 (# sa, m1 #) ->
                   case unmaskAsyncExceptions# (\sb -> getMaskingState# sb) sa of
                     (# sc, m2 #) -> (# sc, (I# m1, I# m2) #)) s1 of
          (# s2, (m1, m2) #) ->
            case maskUninterruptible# (\s -> getMaskingState# s) s2 of
              (# s3, m3 #) -> (# s3, (I# m0, m1, m2, I# m3) #)
  print mStates

  -- catch# and raiseIO#
  caught <- IO $ catch#
    (\s -> raiseIO# (toException (ErrorCall "raw-err")) s)
    (\(_ :: SomeException) s -> (# s, "caught-raw" :: String #))
  putStrLn caught

  -- raiseDivZero#, raiseOverflow#, raiseUnderflow#
  e1 :: Either ArithException Int <- try (evaluate (raiseDivZero# (# #)))
  e2 :: Either ArithException Int <- try (evaluate (raiseOverflow# (# #)))
  e3 :: Either ArithException Int <- try (evaluate (raiseUnderflow# (# #)))
  print (e1, e2, e3)
