module Main where

x :: Int
x = 100

shadowLet :: Int -> Int
shadowLet x =
  let y = x + 1
  in let x = y * 2
     in x + y

shadowDo :: Maybe Int
shadowDo = do
  let x = 3
  x <- Just (x + 4)
  x <- Just (x * 5)
  pure x

guardScope :: Maybe Int -> Int
guardScope m
  | Just x <- m, let y = x + 1, x > 0 = x * 10 + y
  | otherwise = x

main :: IO ()
main = do
  print (shadowLet 5)
  print shadowDo
  print (guardScope (Just 4), guardScope Nothing)
