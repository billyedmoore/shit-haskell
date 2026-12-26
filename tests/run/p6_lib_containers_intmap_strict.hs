module Main where
import Control.Exception (SomeException, evaluate, try)
import qualified Data.IntMap.Strict as IMS

main :: IO ()
main = do
  let m = IMS.fromList [(-5, "neg"), (0, "zero"), (10, "ten"), (100, "hun")]
  print (IMS.toAscList m, IMS.toDescList m)
  print (IMS.lookupLT 10 m, IMS.lookupGT 0 m, IMS.split 10 m)
  print (IMS.update (\s -> Just (s ++ "!")) 0 m)
  r <- try (evaluate (IMS.size (IMS.insert 1 (error "strict-im") IMS.empty))) :: IO (Either SomeException Int)
  print (either (const "FORCED") show r)
