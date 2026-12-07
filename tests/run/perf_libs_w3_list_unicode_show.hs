module Main where

import Data.Char
import Data.List (foldl', (!?))
import Data.Foldable (foldlM, traverse_, mapM_)
import Control.Monad ((>=>), (<=<), foldM)
import Numeric (showHex)
import GHC.Show (showCommaSpace)

main :: IO ()
main = do
  -- Verify ASCII fast paths for isPunctuation and isSymbol match GHC across 0..255 + Unicode
  let ascii = [chr 0 .. chr 255]
      uni = ['\x2000', '\x2010', '\x2014', '\x2026', '\x20AC', '\x2190', '\x2200', '\x2603', '\x3001', '\x3002', '\xFF01', '\xFF04']
      chars = ascii ++ uni
  print [ord c | c <- chars, isPunctuation c]
  print [ord c | c <- chars, isSymbol c]
  print [ord c | c <- ascii, isSpace c]
  print [ord c | c <- ascii, isAlphaNum c]

  -- Direct list foldl / foldl' / length / (!?) + strictness edge cases
  print (foldl (+) (0 :: Int) [1..1000])
  print (foldl' (+) (0 :: Int) [1..1000])
  print (foldl' (\acc x -> if x == 0 then acc else acc + x) (0 :: Int) [0..100])
  -- foldl' laziness on empty list matches GHC
  print (seq (foldl' (\_ _ -> (0 :: Int)) (error "boom") []) () `seq` True)
  print (length [1..1000 :: Int])
  print ([10, 20, 30 :: Int] !? 0, [10, 20, 30 :: Int] !? 2, [10, 20, 30 :: Int] !? 3, [10, 20, 30 :: Int] !? (-1))

  -- Show / ShowS / intToDigit
  print (show (minBound :: Int), show (maxBound :: Int), show (-42 :: Int), show (0 :: Int))
  print (show (42 :: Word), show (0 :: Word))
  print (show 'a', show '\n', show '\DEL', show '\x20AC')
  print (map intToDigit [0..15])
  print (showParen True (showString "abc" . showCommaSpace . showChar 'x') "")
  print (showHex (0xdeadbeef :: Int) "")

  -- Either & Monad helpers
  print (fmap (+ (1 :: Int)) (Right 41 :: Either String Int), fmap (+ (1 :: Int)) (Left "no"))
  print (((Right (+ 1) :: Either String (Int -> Int)) <*> Right 9))
  print (foldM (\a b -> if b > 5 then Left "big" else Right (a + b)) (0 :: Int) [1..5])
  print (foldlM (\a b -> Just (a + b)) (0 :: Int) [1..10])
  print (((\x -> Just (x + 1)) >=> (\x -> Just (x * 2))) (5 :: Int))
  print (((\x -> Just (x + 1)) <=< (\x -> Just (x * 2))) (5 :: Int))
  traverse_ (\x -> if x > 3 then putStr (show x) else pure ()) [1..5 :: Int]
  putStrLn ""
  mapM_ (\x -> putStr (show x)) [1..3 :: Int]
  putStrLn ""
