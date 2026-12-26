{-# LANGUAGE ConstraintKinds, GADTs, RankNTypes, TypeOperators #-}
module Main where
import Data.Kind (Constraint)

data Dict (c :: Constraint) where
  Dict :: c => Dict c

type ShowEq a = (Show a, Eq a)

withDict :: Dict c -> (c => r) -> r
withDict Dict r = r

pairShowEq :: Dict (ShowEq a) -> Dict (ShowEq b) -> Dict (ShowEq (a, b))
pairShowEq Dict Dict = Dict

showIfEq :: Dict (ShowEq a) -> a -> a -> String
showIfEq d x y = withDict d (if x == y then "eq:" ++ show x else "ne:" ++ show x)

main :: IO ()
main = do
  let d = pairShowEq (Dict :: Dict (ShowEq Int)) (Dict :: Dict (ShowEq Bool))
  putStrLn (showIfEq d (1, True) (1, True))
  putStrLn (showIfEq d (1, True) (2, False))
