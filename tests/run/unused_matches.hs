{-# LANGUAGE RecordWildCards, NamedFieldPuns, ViewPatterns, LambdaCase #-}
module Main where

data Box = Box { val :: Int, tag :: Int }

useBox :: Box -> Int
useBox (Box { val, .. }) = val

fnArg :: Int -> Int -> Int
fnArg unusedArg _okArg = 7

lamAndCase :: Maybe Int -> Int
lamAndCase m =
  (\lamUnused _lamOk ->
    case m of
      Just caseUnused -> 1
      Nothing -> 0) (1 :: Int) (2 :: Int)

viewAndLamCase :: Maybe Int -> Int
viewAndLamCase = \case
  Just (id -> viewUnused) -> 10
  Nothing -> 20

asPat :: Maybe Int -> Int
asPat x@(Just _) = 1
asPat Nothing = 0

listComp :: [Int]
listComp = [ 42 | compUnused <- [1, 2 :: Int] ]

main :: IO ()
main = do
  doUnused <- pure (1 :: Int)
  _doOk <- pure (2 :: Int)
  print (useBox (Box 1 2), fnArg 1 2, lamAndCase (Just 3), viewAndLamCase (Just 4), asPat (Just 5), listComp)
