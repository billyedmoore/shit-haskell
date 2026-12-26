module Main where

import Prelude hiding ((.), id)
import Control.Arrow
import Control.Category

main :: IO ()
main = do
  let f = arr (+ 1) >>> (arr (* 2) &&& arr (+ 10)) >>> arr (uncurry (+))
      g = (arr (+ 1) *** arr (* 3))
      h = (arr (+ 100) ||| arr (* 10)) . (arr (+ 1) +++ arr (+ 2))
      k = Kleisli (\x -> if x > 0 then Just (x * 2) else Nothing)
            >>> Kleisli (\y -> Just (y + 1))
      -- ArrowLoop: trace knot-tying for fixed-point pair
      looped = loop (\(x, d) -> (x + d, 10)) (5 :: Int)
  print (f 4, g (2, 5), h (Left 3), h (Right 4), runKleisli k 6, runKleisli k (-1), looped)
