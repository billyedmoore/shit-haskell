-- GHC does not predefine MachDeps.h's word-size macros: code testing WORD_SIZE_IN_BITS
-- without including it takes the `< 64` branch (bytestring-strict-builder's shiftr_w64).
{-# LANGUAGE CPP, MagicHash #-}
import GHC.Base
import GHC.Word (Word64(..))

shiftr_w64 :: Word64 -> Int -> Word64
#if WORD_SIZE_IN_BITS < 64
shiftr_w64 (W64# w) (I# i) = W64# (w `uncheckedShiftRL64#` i)
#else
shiftr_w64 (W64# w) (I# i) = W64# (w `uncheckedShiftRL#` i)
#endif

main :: IO ()
main = do
  print (shiftr_w64 0xff00 8)
#ifdef WORD_SIZE_IN_BITS
  putStrLn "WORD_SIZE_IN_BITS"
#endif
#ifdef SIZEOF_HSWORD
  putStrLn "SIZEOF_HSWORD"
#endif
#ifdef TABLES_NEXT_TO_CODE
  putStrLn "TABLES_NEXT_TO_CODE"
#endif
#include "MachDeps.h"
  print (WORD_SIZE_IN_BITS :: Int, SIZEOF_HSWORD :: Int)
