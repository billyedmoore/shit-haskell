module Main where

data Color = Red | Green | Blue
data Rec = RA { rx :: Int } | RB

incompleteFun :: Color -> Int
incompleteFun Red = 1
incompleteFun Green = 2

overlapFun :: Color -> Int
overlapFun _ = 1
overlapFun Blue = 2

uniLam :: Maybe Int -> Int
uniLam = \(Just x) -> x

recUpd :: Rec -> Rec
recUpd r = r { rx = 5 }

main :: IO ()
main = print (incompleteFun Red, overlapFun Blue, uniLam (Just 3), rx (recUpd (RA 1)))
