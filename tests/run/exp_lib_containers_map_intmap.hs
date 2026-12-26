module Main where
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M

main :: IO ()
main = do
  let m1 = M.fromList [("a", 1 :: Int), ("b", 2), ("d", 4)]
      m2 = M.fromList [("b", 20), ("c", 30)]
      u  = M.unionWith (+) m1 m2
      i  = M.intersectionWith (*) m1 m2
      (lt, mv, gt) = M.splitLookup "b" u
  print (M.toList u, M.toList i)
  print (M.toList lt, mv, M.toList gt)
  print (M.lookupLE "c" m1, M.lookupGE "c" m1)

  let im1 = IM.fromList [(1, 10 :: Int), (3, 30), (5, 50)]
      im2 = IM.alter (Just . maybe 1 (+ 100)) 3 im1
      im3 = IM.alter (Just . maybe 1 (+ 100)) 2 im2
  print (IM.toList im3, IM.foldrWithKey (\k v acc -> acc + k * v) 0 im3)
