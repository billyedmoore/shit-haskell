{-# LANGUAGE TemplateHaskell #-}
-- A typed splice `$$e` with `e :: Code Q t` has type `t`, whatever the syntax it produced: the
-- literal inside `\x -> x * 3` is an Int here, not ambiguous (text-builder-linear's `cast
-- $$(quoteAST ..)`), and `2^62 * 4` wraps around as an Int.
module Main where

import Data.Word (Word8)
import TypedCode

cast :: (Integral a, Integral b) => (b -> b) -> a -> a
cast f a = fromIntegral (f (fromIntegral a))

-- A typed quotation of a local variable inside the splice.
applyTwice :: (Int -> Int) -> Int -> Int
applyTwice g = $$(twiceC [|| g ||])

main :: IO ()
main = do
  print (cast $$(timesThree) (7 :: Word8))
  print (cast $$(divider 100) (12345 :: Int))
  print ($$(bigInt) * 4)
  print (cast $$(timesThree) (100 :: Integer), $$timesThree 5)
  print (applyTwice (+ 1) 5)
