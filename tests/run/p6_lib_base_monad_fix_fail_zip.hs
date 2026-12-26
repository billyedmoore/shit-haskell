module Main where
import Control.Monad.Fix
import Control.Monad.Zip

main :: IO ()
main = do
  -- mfix on Maybe and Either
  print (fmap (take 6) (mfix (\xs -> Just (1 : map (+ 1) xs))) :: Maybe [Int])
  print (fmap (take 5) (mfix (\xs -> Right (0 : 1 : zipWith (+) xs (tail xs)))) :: Either String [Int])
  -- mfix on IO
  xs <- mfix (\ys -> pure (10 : take 4 (map (+ 5) ys)))
  print (xs :: [Int])
  -- MonadFail pattern match failure
  let mf :: Maybe Int -> Maybe Int
      mf m = do Just 1 <- pure m; pure 99
  print (mf (Just 1), mf (Just 2), mf Nothing)
  let lf :: [Maybe Int] -> [Int]
      lf ms = do Just x <- ms; pure (x * 2)
  print (lf [Just 1, Nothing, Just 3, Just 5])
  -- MonadZip
  print (mzip [1, 2, 3 :: Int] "abc")
  print (mzipWith (+) (Just 10) (Just (32 :: Int)), mzipWith (+) (Just (10 :: Int)) Nothing)
  print (munzip [(1 :: Int, 'a'), (2, 'b')])
