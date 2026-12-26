module Main where

data Tree = Leaf Int | Node Tree Int Tree

mkTree :: Int -> Int -> Tree
mkTree 0 v = Leaf v
mkTree d v = Node (mkTree (d - 1) (v * 2)) v (mkTree (d - 1) (v * 2 + 1))

foldT :: Tree -> Int -> Int
foldT (Leaf x) acc = acc + x
foldT (Node l x r) acc = foldT r (foldT l (acc + x))

main :: IO ()
main = print (foldT (mkTree 10 1) 0)
