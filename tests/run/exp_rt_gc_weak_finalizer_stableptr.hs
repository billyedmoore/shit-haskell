module Main where
import Foreign.StablePtr
import System.Mem (performGC, performMajorGC)
import System.Mem.Weak

main :: IO ()
main = do
  sp <- newStablePtr ([1..20 :: Int], "kept")
  performGC
  performMajorGC
  v <- deRefStablePtr sp
  print (sum (fst v), snd v)
  freeStablePtr sp

  let obj = Just (12345 :: Int)
  wk <- mkWeakPtr obj Nothing
  performGC
  m1 <- deRefWeak wk
  print m1
  print obj
  finalize wk
  m2 <- deRefWeak wk
  print m2
