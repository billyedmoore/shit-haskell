{-# LANGUAGE TypeFamilies #-}

module Main where

import StoreInst (Store(..), Box(IntBox, unIntBox, boxTag, BoolBox))

bumpBox :: Box Int -> Box Int
bumpBox b@(IntBox n _) = b { unIntBox = n + 10, boxTag = "bumped" }

flipBox :: Box Bool -> Bool
flipBox (BoolBox b) = not b

main :: IO ()
main = do
  let b1 = putBox (32 :: Int)
      b2 = bumpBox b1
  print (getBox b1, getBox b2, unIntBox b2, boxTag b2, b1 == b2)
  let bb = putBox True
  print (bb, getBox bb, flipBox bb)
