module Main where
import qualified Data.IntMap.Strict as IM

main :: IO ()
main = do
  let m1 = IM.fromList [(1, 10 :: Int), (2, 20), (4, 40)]
      m2 = IM.fromList [(2, 5), (3, 30), (4, 4)]
      merged = IM.mergeWithKey
        (\_ a b -> if a + b > 25 then Just (a + b) else Nothing)
        (IM.map negate)
        (IM.map (* 2))
        m1 m2
  print (IM.toAscList merged)
  print (IM.toAscList (IM.unionWith (+) m1 m2))
  print (IM.toAscList (IM.intersectionWith (-) m1 m2))
  print (IM.toAscList (IM.difference m1 m2))
  let (lo, mv, hi) = IM.splitLookup 2 m1
  print (IM.toAscList lo, mv, IM.toAscList hi)
  print (IM.mapAccum (\acc v -> (acc + v, acc + v)) 0 m1)
  print (IM.alterF (\old -> [maybe (Just 99) (Just . (+ 1)) old, Nothing]) 2 m1)
