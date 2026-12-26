{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH.Syntax (liftTyped)

tVal :: Int
tVal = $$( [|| (6 :: Int) * 7 ||] )

tLifted :: [Int]
tLifted = $$( liftTyped [1, 2, 3, 4 :: Int] )

main :: IO ()
main = print (tVal, tLifted)
