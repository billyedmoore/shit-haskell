{-# LANGUAGE PackageImports, ImportQualifiedPost #-}
module Main where

import "base" Data.List qualified as U
import "base" Data.Maybe qualified as U
import "containers" Data.Map.Strict qualified as M

main :: IO ()
main = do
  let xs = U.sort [3, 1, 2 :: Int]
      mv = U.fromMaybe 0 (Just 9)
      mp = M.fromList [("a", 1 :: Int), ("b", 2)]
  print (xs, mv, M.lookup "b" mp)
