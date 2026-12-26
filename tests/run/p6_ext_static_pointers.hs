{-# LANGUAGE StaticPointers #-}
module Main where
import GHC.StaticPtr

topFn :: Int -> Int
topFn x = x * 3 + 1

main :: IO ()
main = do
  let sp :: StaticPtr (Int -> Int)
      sp = static topFn
  print (deRefStaticPtr sp 10)
  mSp <- unsafeLookupStaticPtr (staticKey sp) :: IO (Maybe (StaticPtr (Int -> Int)))
  case mSp of
    Just sp2 -> print (deRefStaticPtr sp2 20)
    Nothing  -> putStrLn "missing"
