module Main (main) where

import Control.Monad.Zip (mzip, mzipWith, munzip)
import Data.Array.Byte (ByteArray)
import Data.Bifoldable1 (bifold1, bifoldMap1)
import Data.Bool (bool)
import Data.Foldable1 (fold1, foldMap1, foldr1, foldl1', toNonEmpty, maximum, minimum, intercalate1)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Semigroup (Sum(..), Max(..))
import Data.Unique (newUnique, hashUnique)
import Data.Word (Word8)
import GHC.Exts (fromList, toList)
import Prelude hiding (foldr1, maximum, minimum)
import Text.Show.Functions ()

main :: IO ()
main = do
  -- Foldable1
  let ne = (3 :: Int) :| [1, 4, 1, 5, 9, 2]
  print (fold1 (fmap Sum ne))
  print (foldMap1 Max ne)
  print (foldr1 (-) ne, foldl1' (-) ne)
  print (maximum ne, minimum ne, toNonEmpty ne)
  print (intercalate1 "," (fmap show ne))

  -- Bifoldable1
  print (bifold1 (Left (Sum (10 :: Int)) :: Either (Sum Int) (Sum Int)))
  print (bifoldMap1 Sum (Sum . (* 10)) (Right 7 :: Either Int Int))

  -- Data.Array.Byte
  let ba1, ba2 :: ByteArray
      ba1 = fromList ([10, 20, 30, 40] :: [Word8])
      ba2 = fromList ([10, 20, 31, 40] :: [Word8])
  print (toList ba1 :: [Word8])
  print (ba1 == ba1, ba1 < ba2, compare ba2 ba1)

  -- Data.Unique
  u1 <- newUnique
  u2 <- newUnique
  u3 <- newUnique
  print (u1 /= u2, u2 /= u3, u1 < u2, u2 < u3, hashUnique u1 /= hashUnique u2 || u1 /= u2)

  -- MonadZip, Data.Bool, Text.Show.Functions
  print (mzip [1, 2, 3 :: Int] "abc")
  print (mzipWith (+) (Just (10 :: Int)) (Just 20), mzipWith (+) (Just (10 :: Int)) Nothing)
  print (munzip [(1 :: Int, 'a'), (2, 'b')])
  print (bool "no" "yes" True, bool "no" "yes" False)
  print (show ((+ (1 :: Int)) :: Int -> Int))
