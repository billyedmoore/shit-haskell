{-# LANGUAGE MonadComprehensions, OverloadedLists, OverloadedStrings, ParallelListComp, RebindableSyntax, RecursiveDo, TransformListComp #-}
module Main where
import qualified Prelude as P
import Prelude (Bool(..), Int, Integer, IO, Maybe(..), Show(..), String, ($), (+), (*), (-), (==), (<=), print, putStrLn, return, fmap, pure, (<*>), (>>=), (>>), fromIntegral, reverse, length, head)
import Control.Monad.Fix (mfix)
import GHC.Exts (IsList(..), IsString(..), groupWith, sortWith)

-- Custom RebindableSyntax hooks: ifThenElse, fromInteger, negate.
ifThenElse :: Int -> a -> a -> a
ifThenElse 0 _ f = f
ifThenElse _ t _ = t

fromInteger :: Integer -> Int
fromInteger = P.fromInteger

negate :: Int -> Int
negate n = P.negate n * 10

fail :: String -> Maybe a
fail _ = Nothing

-- TransformListComp + ParallelListComp + MonadComprehensions.
compTests :: ([Int], [(Int, Int)], Maybe Int)
compTests =
  let c1 = [ x | x <- [3, 1, 4, 1, 5], then sortWith by x ]
      c2 = [ (a, b) | a <- [1, 2, 3] | b <- [10, 20, 30] ]
      c3 = [ x + y | x <- Just 4, y <- Just 6 ]
  in (c1, c2, c3)

-- RecursiveDo with mdo.
mdoDemo :: Maybe [Int]
mdoDemo = mdo
  xs <- Just (1 : ys)
  ys <- Just (2 : P.take 2 xs)
  pure (P.take 5 xs)

main :: IO ()
main = do
  putStrLn (if (1 :: Int) then "truthy" else "falsy")
  putStrLn (if (0 :: Int) then "truthy" else "falsy")
  print (negate 3)
  print compTests
  print mdoDemo
  let failRes :: Maybe Int
      failRes = do
        Just x <- Just (Nothing :: Maybe Int)
        pure x
  print failRes
