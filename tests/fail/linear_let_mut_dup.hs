{-# LANGUAGE LinearTypes #-}
module Main where

-- GHC 9.12.2's typechecker has a soundness bug on unannotated mutually recursive `let`
-- bindings that GHC's own `-dcore-lint` rejects; hsc rejects it directly during typechecking.
dupMut :: a %1 -> [a]
dupMut x = let a = x : b; b = a in a

main :: IO ()
main = print (take 2 (dupMut (1 :: Int)))
