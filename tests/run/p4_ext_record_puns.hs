{-# LANGUAGE Haskell2010, RecordPuns #-}
module Main where

data Vec2 = Vec2 { vx :: Int, vy :: Int } deriving Show

swapVec :: Vec2 -> Vec2
swapVec Vec2{vx, vy} = let x = vy; y = vx in Vec2{vx = x, vy = y}

mkVec :: Int -> Int -> Vec2
mkVec vx vy = Vec2{vx, vy}

main :: IO ()
main = print (swapVec (mkVec 3 7))
