{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE GADTs #-}
module Main where

data Tag a where
  TInt  :: Tag Int
  TBool :: Tag Bool

-- 0-argument \cases with guards
classify :: Int -> String
classify n = (\cases | n < 0 -> "neg" | n == 0 -> "zero" | otherwise -> "pos")

-- 1-argument \cases
describeMaybe :: Maybe Int -> String
describeMaybe = \cases
  Nothing -> "nothing"
  (Just x) | x > 10 -> "big"
           | otherwise -> "small:" ++ show x

-- 2-argument \cases
combine :: Maybe Int -> Maybe Int -> Int
combine = \cases
  (Just x) (Just y) -> x + y
  (Just x) Nothing  -> x
  Nothing  (Just y) -> y
  Nothing  Nothing  -> 0

-- 2-argument \cases with GADT refinement
evalTag :: Tag a -> a -> String
evalTag = \cases
  TInt  n -> "int:" ++ show (n + 1)
  TBool b -> "bool:" ++ show (not b)

-- Laziness: second arg shouldn't be forced when first matches Nothing
firstOrDefault :: Maybe Int -> Int -> Int
firstOrDefault = \cases
  Nothing  _ -> 0
  (Just x) y -> x + y

main :: IO ()
main = do
  putStrLn (classify (-3))
  putStrLn (classify 0)
  putStrLn (classify 5)
  putStrLn (describeMaybe Nothing)
  putStrLn (describeMaybe (Just 4))
  putStrLn (describeMaybe (Just 20))
  print (combine (Just 3) (Just 4))
  print (combine (Just 3) Nothing)
  print (combine Nothing (Just 4))
  print (combine Nothing Nothing)
  putStrLn (evalTag TInt 41)
  putStrLn (evalTag TBool True)
  print (firstOrDefault Nothing (error "should not be forced"))
  print (firstOrDefault (Just 10) 5)
