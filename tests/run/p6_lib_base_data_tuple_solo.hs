module Main where
import Data.Foldable (toList)
import Data.Tuple

main :: IO ()
main = do
  let s = MkSolo (42 :: Int)
  print (getSolo s, fmap (+ 1) s, toList s)
  print (do a <- MkSolo (10 :: Int); b <- MkSolo 32; pure (a + b))
  print (swap (1 :: Int, "hi"), curry fst 3 4, uncurry (+) (3 :: Int, 4))
  print (fmap (* 3) ("tag", 7 :: Int), traverse Just ("tag", 7 :: Int))
