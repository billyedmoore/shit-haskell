{-# LANGUAGE LinearTypes #-}
module Main where

-- GHC 9.12.2's typechecker has a soundness bug on unannotated recursive `let` bindings
-- that GHC's own `-dcore-lint` rejects; hsc rejects it directly during typechecking.
dupInf :: a %1 -> [a]
dupInf x = let xs = x : xs in xs

main :: IO ()
main = print (take 2 (dupInf (1 :: Int)))
