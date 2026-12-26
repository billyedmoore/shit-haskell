module Main where
import qualified Data.IntSet as IS

main :: IO ()
main = do
  let s1 = IS.fromList [-100, -1, 0, 1, 63, 64, 128]
      s2 = IS.fromList [-1, 0, 2, 64, 200]
  print (IS.toAscList (IS.union s1 s2))
  print (IS.toDescList (IS.intersection s1 s2))
  print (IS.toAscList (IS.difference s1 s2))
  print (IS.findMin s1, IS.findMax s1, IS.lookupLT 64 s1, IS.lookupGT 0 s1)
  print (IS.deleteFindMin s1, IS.deleteFindMax s1)
