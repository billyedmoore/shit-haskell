module Main where
import Control.Exception (SomeException, evaluate, try)
import qualified Data.Map.Strict as MS

main :: IO ()
main = do
  let m1 = MS.fromList [(1 :: Int, "a"), (2, "b"), (3, "c")]
      m2 = MS.fromListWith (++) [(1, "x"), (2, "y"), (4, "z")]
  print (MS.toList (MS.unionWith (++) m1 m2))
  print (MS.toList (MS.intersectionWith (++) m1 m2))
  print (MS.toList (MS.difference m1 m2))
  print (MS.lookupLT 3 m1, MS.lookupGE 2 m1, MS.splitLookup 2 m1)
  print (MS.alter (maybe (Just "new") (Just . (++ "!"))) 2 m1)
  -- Strict Map forces inserted value to WHNF immediately:
  r <- try (evaluate (MS.size (MS.insert (1 :: Int) (error "strict-val") MS.empty))) :: IO (Either SomeException Int)
  print (either (const "FORCED") show r)
