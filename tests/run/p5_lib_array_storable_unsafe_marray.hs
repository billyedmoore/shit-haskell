{-# LANGUAGE ScopedTypeVariables #-}
module Main (main) where

import Control.Monad.ST (ST, runST)
import Data.Array.IArray ((!), bounds, elems, accumArray, ixmap, amap)
import Data.Array.MArray (newArray, readArray, writeArray, getElems, getBounds)
import Data.Array.ST (STUArray, runSTUArray)
import Data.Array.Storable (StorableArray, withStorableArray)
import Data.Array.Unboxed (UArray)
import Data.Array.Unsafe (unsafeFreeze, unsafeThaw, castSTUArray)
import Data.Int (Int32)
import Data.Word (Word32)
import Foreign.Storable (peekElemOff, pokeElemOff)

main :: IO ()
main = do
  -- StorableArray + withStorableArray raw pointer mutation
  sa <- newArray (0 :: Int, 3) (10 :: Int32) :: IO (StorableArray Int Int32)
  writeArray sa 1 25
  withStorableArray sa $ \ptr -> do
    v <- peekElemOff ptr 1
    pokeElemOff ptr 2 (v * 2)
  print =<< getBounds sa
  print =<< getElems sa

  -- UArray: accumArray, ixmap, amap
  let hist :: UArray Int Int
      hist = accumArray (+) 0 (0, 4) [(1, 10), (3, 5), (1, 7), (4, 2)]
      rev :: UArray Int Int
      rev = ixmap (0, 4) (\i -> 4 - i) hist
      doubled :: UArray Int Int
      doubled = amap (* 2) rev
  print (bounds hist, elems hist, elems rev, elems doubled, hist ! 1)

  -- STUArray + unsafeFreeze / unsafeThaw / castSTUArray
  let arr1 :: UArray Int Int32
      arr1 = runSTUArray $ do
        a <- newArray (0, 3) (0 :: Int32)
        writeArray a 0 100
        writeArray a 1 (-1)
        writeArray a 2 42
        writeArray a 3 7
        pure a
      castWords :: [Word32]
      castWords = runST (doCast arr1)
        where
          doCast :: forall s. UArray Int Int32 -> ST s [Word32]
          doCast a = do
            ma <- unsafeThaw a :: ST s (STUArray s Int Int32)
            mw <- castSTUArray ma :: ST s (STUArray s Int Word32)
            getElems mw
      frozenAgain :: UArray Int Int32
      frozenAgain = runST doFreeze
        where
          doFreeze :: forall s. ST s (UArray Int Int32)
          doFreeze = do
            ma <- newArray (0, 2) (5 :: Int32) :: ST s (STUArray s Int Int32)
            writeArray ma 1 99
            unsafeFreeze ma
  print (elems arr1, castWords, elems frozenAgain)
