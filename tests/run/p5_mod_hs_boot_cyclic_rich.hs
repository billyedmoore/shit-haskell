{-# LANGUAGE TypeFamilies #-}
module Main (main) where

import P5BootA
import P5BootB

famInt :: FamB Int
famInt = "boot-tf"

famNode :: FamB NodeA
famNode = 99

main :: IO ()
main = do
  let tree = LinkA (LinkB (LinkA (LeafB 10)))
  print (evalA tree, scoreB tree, scoreB (TagB 7))
  print (WrapB (42 :: Int), famInt, famNode)
