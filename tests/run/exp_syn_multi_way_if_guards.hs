{-# LANGUAGE MultiWayIf, PatternGuards #-}
module Main where

grade :: Maybe Int -> Int -> String
grade m bonus =
  if | Just n <- m, let s = n + bonus, s >= 90 -> "A:" ++ show s
     | Just n <- m, let s = n + bonus, s >= 70 -> "B:" ++ show s
     | Just n <- m -> "C:" ++ show (n + bonus)
     | bonus > 10  -> "bonus"
     | otherwise   -> "none"

main :: IO ()
main = mapM_ putStrLn
  [ grade (Just 85) 10
  , grade (Just 72) 5
  , grade (Just 50) 1
  , grade Nothing 15
  , grade Nothing 0
  ]
