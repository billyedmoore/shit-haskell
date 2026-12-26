{-# LANGUAGE DisambiguateRecordFields, DuplicateRecordFields, NamedFieldPuns, NoFieldSelectors, OverloadedRecordDot #-}
module Main where

data Inner = Inner { val :: Int, label :: String } deriving Show
data Outer = Outer { inner :: Inner, label :: String } deriving Show

showOuter :: Outer -> String
showOuter o = o.label ++ "/" ++ o.inner.label ++ "=" ++ show o.inner.val

mkOuter :: Int -> String -> String -> Outer
mkOuter val l1 l2 =
  let inner = Inner { val, label = l1 }
  in Outer { inner, label = l2 }

main :: IO ()
main = do
  let o = mkOuter 99 "in" "out"
  putStrLn (showOuter o)
  let Outer { inner = Inner { val } } = o
  print val
