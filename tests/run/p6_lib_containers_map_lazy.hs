module Main where
import qualified Data.Map.Lazy as ML

main :: IO ()
main = do
  -- Lazy Map does NOT force unused values (unlike Data.Map.Strict):
  let m = ML.insert (1 :: Int) (error "lazy-val") (ML.singleton 2 "ok")
  print (ML.size m, ML.member 1 m, ML.lookup 2 m)
  let m2 = ML.fromList [(k, k * k) | k <- [1..10 :: Int]]
  print (ML.foldrWithKey (\k v acc -> (k, v) : acc) [] (ML.filter even m2))
  print (ML.mapAccum (\acc v -> (acc + v, acc)) 0 (ML.fromList [(1 :: Int, 10), (2, 20), (3, 30)]))
