{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}
module Main where

newtype Box a = Box { unBox :: a } deriving (Show)

data Rec
  = RA { rx :: Int, ry :: Bool }
  | RB

pattern PA :: Int -> Rec
pattern PA { px } = RA px True

-- 1-element unboxed tuple (# x #) must be exhaustive.
unbox1 :: (# Int #) -> Int
unbox1 (# n #) = n

-- OverloadedStrings over String still expands "" to [] so "" + (_:_) is exhaustive.
isEmptyStr :: String -> Bool
isEmptyStr "" = True
isEmptyStr (_ : _) = False

-- Refutable field inside Pat::Rec in a do-block desugars via MonadFail (no -Wincomplete-uni-patterns).
doRecRefutable :: Maybe (Box (Maybe Int)) -> Maybe Int
doRecRefutable m = do
  Box { unBox = Just x } <- m
  pure x

-- View pattern must not false-positive under -Wall -Werror.
viewPositive :: Int -> Int
viewPositive ((> 0) -> True) = 1
viewPositive _ = 0

-- Pattern-synonym record update must not trigger -Wincomplete-patterns under -Wall -Werror.
updPatsyn :: Rec -> Rec
updPatsyn r = r { px = 77 }

main :: IO ()
main = do
  print (unbox1 (# 42 #))
  print (isEmptyStr "", isEmptyStr "hi")
  print (doRecRefutable (Just (Box (Just 9))), doRecRefutable (Just (Box Nothing)))
  print (viewPositive 5, viewPositive (-1))
  case updPatsyn (RA 1 True) of
    RA x y -> print (x, y)
    RB -> print (0 :: Int, False)
