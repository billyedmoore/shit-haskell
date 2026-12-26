module Main where
import qualified Data.IntMap.Lazy as IML

main :: IO ()
main = do
  let m = IML.insert (-1) (error "lazy-im") (IML.fromList [(1, "a"), (2, "b")])
  print (IML.size m, IML.member (-1) m, IML.lookup 1 m, IML.lookup 2 m)
  print (IML.toList (IML.unionWith (++) (IML.singleton 1 "x") (IML.singleton 1 "y")))
