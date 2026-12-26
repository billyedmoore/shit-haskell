{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import Control.Exception (ErrorCall(..), toException)

main :: IO ()
main = do
  res <- IO $ \s0 ->
    case newTVar# (10 :: Int) s0 of
      (# s1, tv #) ->
        case readTVarIO# tv s1 of
          (# s2, v0 #) ->
            let tx1 s =
                  case readTVar# tv s of
                    (# s', x #) ->
                      case writeTVar# tv (x + 5) s' of
                        s'' -> (# s'', x #)
            in case atomically# tx1 s2 of
                 (# s3, old #) ->
                   -- catchRetry# with retry# fallback
                   let tx2 = catchRetry#
                               (\s -> case writeTVar# tv 999 s of s' -> retry# s')
                               (\s -> case readTVar# tv s of
                                        (# s', x #) ->
                                          case writeTVar# tv (x + 1) s' of
                                            s'' -> (# s'', x #))
                   in case atomically# tx2 s3 of
                        (# s4, afterRetry #) ->
                          -- catchSTM# catching a raised exception and rolling back write
                          let tx3 = catchSTM#
                                      (\s -> case writeTVar# tv 888 s of
                                               s' -> raiseIO# (toException (ErrorCall "boom")) s')
                                      (\(_ :: ErrorCall) s -> readTVar# tv s)
                          in case atomically# tx3 s4 of
                               (# s5, afterCatch #) ->
                                 case readTVarIO# tv s5 of
                                   (# s6, fin #) ->
                                     (# s6, (v0, old, afterRetry, afterCatch, fin) #)
  print res
