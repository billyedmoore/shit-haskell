{-# LANGUAGE MonadComprehensions, ParallelListComp, TransformListComp #-}
module Main where
import GHC.Exts (groupWith, sortWith)

maybeComp :: Maybe Int -> Maybe Int -> Maybe Int
maybeComp mx my = [x * 10 + y | x <- mx, y <- my, x + y > 5]

parComp :: [(Int, Char)]
parComp = [(x, c) | x <- [1..4] | c <- ['a'..'z']]

transComp :: [(Int, [String])]
transComp =
  [ (the len, name)
  | (len, name) <- [(3, "cat"), (2, "go"), (3, "dog"), (2, "hi"), (1, "a")]
  , then sortWith by len
  , then group by len using groupWith
  ]
  where the (x:_) = x; the [] = error "empty"

main :: IO ()
main = do
  print (maybeComp (Just 3) (Just 4), maybeComp (Just 1) (Just 2), maybeComp Nothing (Just 9))
  print parComp
  print transComp
