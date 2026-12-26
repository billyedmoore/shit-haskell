module Main where
import qualified Data.Map.Lazy as ML
import qualified Data.Map.Merge.Lazy as MML

main :: IO ()
main = do
  let a = ML.fromList [(1 :: Int, 10 :: Int), (2, 20), (3, 30)]
      b = ML.fromList [(2, 5), (3, 7), (4, 9)]
      m = MML.merge
            (MML.mapMissing (\_ x -> x * 10))
            (MML.mapMissing (\_ y -> negate y))
            (MML.zipWithMatched (\_ _ _ -> error "lazy-merge-val"))
            a b
  -- Only lookup non-matched keys; lazy merge must not force matched error values:
  print (ML.size m, ML.lookup 1 m, ML.lookup 4 m)
