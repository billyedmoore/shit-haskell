{-# LANGUAGE ImportQualifiedPost, PackageImports, TypeFamilies #-}
module Main where
import "base" Data.List qualified as L
import LeftReexp
import RightOrphan ()

extractF :: F Wrapped -> Int
extractF n = n + 1

main :: IO ()
main = do
  putStrLn (tagOf (Wrapped 7))
  print (extractF 41)
  -- Right-associative fixity (infixr 7 +++) propagated through transitive re-export:
  -- 1 +++ (2 +++ 3) = 1 +++ 23 = 33 (whereas left-assoc would be (1 +++ 2) +++ 3 = 12 +++ 3 = 123).
  print (1 +++ 2 +++ 3)
  print (L.sort [3, 1, 2 :: Int])
