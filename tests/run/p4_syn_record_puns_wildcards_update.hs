{-# LANGUAGE NamedFieldPuns, RecordWildCards #-}
module Main where

data Rec a = Rec { rKey :: String, rVal :: a, rTag :: Int } deriving Show

rebindRec :: Rec Int -> Rec String
rebindRec Rec{ rVal = v, .. } =
  let rVal = show (v + rTag)
  in Rec{ rTag = rTag * 2, .. }

polyUpdate :: Rec Int -> Rec Bool
polyUpdate r = r { rVal = rVal r > 0 }

main :: IO ()
main = do
  let r0 = Rec { rKey = "k", rVal = 10, rTag = 3 }
  print (rebindRec r0)
  print (polyUpdate r0)
  let Rec{ rKey, rTag } = r0
  print (rKey, rTag)
