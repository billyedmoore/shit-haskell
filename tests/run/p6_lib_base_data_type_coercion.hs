{-# LANGUAGE GADTs, TypeOperators #-}
module Main where
import Data.Type.Coercion
import Data.Type.Equality ((:~:)(..))

newtype Age = Age Int deriving Show
newtype Score = Score Age deriving Show

main :: IO ()
main = do
  let c1 = Coercion :: Coercion Int Age
      c2 = Coercion :: Coercion Age Score
      c3 = trans c1 c2
      c4 = sym c3
  print (coerceWith c3 42)
  print (coerceWith c4 (Score (Age 99)))
  let cList = repr (Refl :: [Int] :~: [Int])
  print (coerceWith cList [1, 2, 3 :: Int])
