module Main where
import Control.Exception (SomeException, evaluate, try)
import qualified Data.Map.Merge.Strict as MMS
import qualified Data.Map.Strict as MS

main :: IO ()
main = do
  let a = MS.fromList [(1 :: Int, 10 :: Int), (2, 20), (3, 30)]
      b = MS.fromList [(2, 5), (3, 7), (4, 9)]
      m = MMS.merge
            (MMS.mapMissing (\_ x -> x * 10))
            (MMS.mapMissing (\_ y -> negate y))
            (MMS.zipWithMatched (\_ x y -> x + y))
            a b
  print (MS.toList m)
  r <- try (evaluate (MS.size (MMS.merge MMS.preserveMissing MMS.dropMissing
         (MMS.zipWithMatched (\_ _ _ -> error "strict-merge")) a b))) :: IO (Either SomeException Int)
  print (either (const "FORCED") show r)
