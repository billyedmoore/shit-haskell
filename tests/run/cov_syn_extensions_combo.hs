{-# LANGUAGE LambdaCase, MultiWayIf, BlockArguments #-}
module Main where

classify :: Maybe Int -> String
classify = \case
  Nothing -> "none"
  Just n
    | n < 0 -> "neg"
    | n == 0 -> "zero"
    | otherwise -> "pos:" ++ show n

pairOp :: Int -> Int -> String
pairOp = \cases
  0 0 -> "origin"
  0 y -> "y=" ++ show y
  x 0 -> "x=" ++ show x
  x y
    | x == y -> "diag:" ++ show x
    | otherwise -> show (x + y)

multiIf :: Int -> Int -> String
multiIf x y =
  if | x < 0, y < 0 -> "Q3"
     | Just d <- safeDiv x y, d > 2 -> "big:" ++ show d
     | x == y -> "eq"
     | otherwise ->
         if | x > y -> "gt"
            | otherwise -> "lt"
  where
    safeDiv _ 0 = Nothing
    safeDiv a b = Just (a `div` b)

applyTwice :: (a -> a) -> a -> a
applyTwice f x = f (f x)

main :: IO ()
main = do
  print (map classify [Nothing, Just (-3), Just 0, Just 7])
  print [pairOp x y | x <- [0, 2], y <- [0, 2, 5]]
  print [multiIf x y | x <- [-1, 0, 10, 3], y <- [-1, 0, 3]]
  print (applyTwice \case { n | even n -> n `div` 2; n -> n * 3 + 1 } (6 :: Int))
  res <- fmap (* 10) do
    let base = 4 :: Int
    pure (base + 3)
  print res
  print (show case (1 :: Int) + 2 of { 3 -> "three"; _ -> "other" })
  print (id if | True -> "mw-block" | otherwise -> "no")
