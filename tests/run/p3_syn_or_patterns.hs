{-# LANGUAGE OrPatterns, ViewPatterns #-}
module Main where

data Color = Red | Green | Blue | RGB Int Int Int
  deriving (Show)

classify :: Color -> String
classify (Red; Green) = "warm-or-leaf"
classify Blue         = "cool"
classify (RGB 0 0 0; RGB 255 255 255) = "extreme"
classify (RGB _ _ _)  = "other-rgb"

-- Nested or-patterns and view patterns inside or-patterns + guards.
nestedOr :: Maybe (Either Int Bool) -> String
nestedOr (Nothing; Just (Right False)) = "empty-or-false"
nestedOr (Just (Left (abs -> 1); Left (abs -> 2))) = "small-abs"
nestedOr (Just (Left n))
  | n > 10 = "big"
  | otherwise = "mid"
nestedOr (Just (Right True)) = "true"

main :: IO ()
main = do
  mapM_ (putStrLn . classify) [Red, Green, Blue, RGB 0 0 0, RGB 255 255 255, RGB 1 2 3]
  mapM_ (putStrLn . nestedOr)
    [ Nothing
    , Just (Right False)
    , Just (Left (-1))
    , Just (Left 2)
    , Just (Left 5)
    , Just (Left 42)
    , Just (Right True)
    ]
