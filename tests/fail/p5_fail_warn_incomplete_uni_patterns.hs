module Main (main) where

unJust :: Maybe Int -> Int
unJust = \(Just x) -> x

main :: IO ()
main = print (unJust (Just 1))
