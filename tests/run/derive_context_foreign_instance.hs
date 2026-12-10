{-# LANGUAGE DeriveDataTypeable, DeriveTraversable, DataKinds #-}
-- Derived contexts reduced through another module's instances (th-desugar's
-- `newtype OMap k v = OMap (Bias L (OM.OMap k v)) deriving (Data, Traversable, ..)`):
-- `Typeable 'L` needs nothing, and `Traversable (OM k)` needs `Ord k`.
import Data.Data
import OMapLib

newtype O k v = O (Bias 'L (OM k v))
  deriving (Data, Foldable, Functor, Eq, Ord, Read, Show, Traversable)

main :: IO ()
main = do
  let o = O (Bias (fromList [(1 :: Int, 'a'), (2, 'b')]))
  print o
  print (fmap succ o)
  print (sum (fmap fromEnum o))
  r <- traverse (\c -> succ c <$ print c) o
  print r
  print (dataTypeOf o)
