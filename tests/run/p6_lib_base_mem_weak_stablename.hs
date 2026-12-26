module Main where
import System.Mem
import System.Mem.StableName
import System.Mem.Weak

main :: IO ()
main = do
  let x = [1, 2, 3 :: Int]
  sn1 <- makeStableName x
  sn2 <- makeStableName x
  print (eqStableName sn1 sn2, hashStableName sn1 == hashStableName sn2)
  w <- mkWeakPtr x Nothing
  mv1 <- deRefWeak w
  print (fmap length mv1)
  performMinorGC
  performGC
  finalize w
  mv2 <- deRefWeak w
  print (fmap length mv2)
