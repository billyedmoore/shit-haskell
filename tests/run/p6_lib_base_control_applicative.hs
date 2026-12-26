module Main where
import Control.Applicative

main :: IO ()
main = do
  let z1 = ZipList [1, 2, 3 :: Int]
      z2 = ZipList [10, 20, 30, 40 :: Int]
  print (getZipList (liftA2 (+) z1 z2))
  print (getZipList (liftA3 (\a b c -> a + b + c) z1 z2 (pure 100)))
  print ([1, 2 :: Int] <**> [(+ 10), (* 2)])
  print (optional (Nothing :: Maybe Int), optional (Just (5 :: Int)))
  print ((Nothing <|> Just 7 <|> Just (9 :: Int)))
  print (unwrapMonad (liftA2 (+) (WrapMonad (Just 3)) (WrapMonad (Just (4 :: Int)))))
