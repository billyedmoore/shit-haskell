module Main where
import Control.Arrow
import Control.Category (Category(..))
import Prelude hiding (id, (.))

main :: IO ()
main = do
  let f = (+ 1) >>> (* 2) :: Int -> Int
      g = (* 2) <<< (+ 1) :: Int -> Int
  print (f 5, g 5)
  print ((first (+ 10) >>> second (* 3)) (1 :: Int, 2 :: Int))
  print (((+ 1) *** (* 4)) (5 :: Int, 6 :: Int))
  print (((+ 1) &&& (* 4)) (5 :: Int))
  print (map (left (+ 10) >>> right (* 2)) [Left 1, Right 3 :: Either Int Int])
  print (map (((+ 10) +++ (* 2)) >>> (show ||| (\n -> "R:" ++ show n))) [Left 1, Right 3 :: Either Int Int])
  let k = Kleisli (\x -> if x > 0 then Just (x * 2) else Nothing) >>> Kleisli (\y -> Just (y + 1))
  print (runKleisli k (5 :: Int), runKleisli k (-1))
  -- ArrowLoop trace:
  let fibStep = loop (\(n, ~(a, b)) -> (take n a, (0 : b, 1 : zipWith (+) a b)))
  print (fibStep 10 :: [Int])
