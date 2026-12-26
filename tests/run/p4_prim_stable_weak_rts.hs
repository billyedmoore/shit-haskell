{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import Data.IORef
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr(..))
import Foreign.StablePtr (freeStablePtr)
import GHC.Stable (StablePtr(..))

data Color = Red | Green | Blue

main :: IO ()
main = do
  -- StablePtr# + OffAddr
  allocaBytes 16 $ \(Ptr addr) -> do
    (v1, v2, sp) <- IO $ \s0 ->
      case makeStablePtr# ("hello" :: String) s0 of
        (# s1, sp #) ->
          let s2 = writeStablePtrOffAddr# addr 0# sp s1
          in case readStablePtrOffAddr# addr 0# s2 of
               (# s3, sp2 #) ->
                 case indexStablePtrOffAddr# addr 0# of
                   sp3 ->
                     case deRefStablePtr# sp2 s3 of
                       (# s4, a #) ->
                         case deRefStablePtr# sp3 s4 of
                           (# s5, b #) -> (# s5, (a, b, StablePtr sp) #)
    freeStablePtr sp
    print (v1 :: String, v2 :: String)

  -- StableName#
  let box = Just (42 :: Int)
  snOk <- IO $ \s0 ->
    case makeStableName# box s0 of
      (# s1, sn1 #) ->
        case makeStableName# box s1 of
          (# s2, sn2 #) ->
            let eq = I# (eqStableName# sn1 sn2)
                h1 = I# (stableNameToInt# sn1)
                h2 = I# (stableNameToInt# sn2)
            in (# s2, (eq == 1, h1 == h2) #)
  print snOk

  -- Weak# + finalizeWeak# + mkWeakNoFinalizer# + keepAlive# + noDuplicate#
  finRef <- newIORef False
  wRes <- IO $ \s0 ->
    let s1 = noDuplicate# s0
        fin :: State# RealWorld -> (# State# RealWorld, () #)
        fin = case writeIORef finRef True of IO f -> f
    in case mkWeak# box ("payload" :: String) fin s1 of
         (# s2, wk #) ->
           case mkWeakNoFinalizer# box (7 :: Int) s2 of
             (# s3, wk2 #) ->
               keepAlive# box s3 $ \s4 ->
                 case deRefWeak# wk s4 of
                   (# s5, ok1, val1 #) ->
                     case deRefWeak# wk2 s5 of
                       (# s6, ok2, val2 #) ->
                         case finalizeWeak# wk s6 of
                           (# s7, hasFin, act #) ->
                             case hasFin of
                               0# -> (# s7, (I# ok1, val1, I# ok2, val2, I# hasFin) #)
                               _  -> case act s7 of
                                       (# s8, _ #) -> (# s8, (I# ok1, val1, I# ok2, val2, I# hasFin) #)
  finRan <- readIORef finRef
  print (wRes, finRan)

  -- spark#, numSparks#, getSpark#, dataToTag#
  spRes <- IO $ \s0 ->
    case spark# (100 :: Int) s0 of
      (# s1, x #) ->
        case numSparks# s1 of
          (# s2, n #) ->
            case getSpark# s2 of
              (# s3, flag, _ #) -> (# s3, (x, I# n >= 0, I# flag >= 0) #)
  print spRes
  print (I# (dataToTag# Red), I# (dataToTag# Green), I# (dataToTag# Blue))
