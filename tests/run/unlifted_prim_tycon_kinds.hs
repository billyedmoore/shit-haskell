{-# LANGUAGE MagicHash, UnboxedTuples, UnliftedNewtypes, RoleAnnotations #-}
-- primitive-unlifted's TArray: GHC.Prim's boxed unlifted types (`MutVar# s a`, `TVar# s a`,
-- `Array# a`) have kind `UnliftedType`, so they fill an `UnliftedType` parameter.
import GHC.Exts
import GHC.IO (IO (..))
import GHC.IORef (IORef (..))
import GHC.STRef (STRef (..))
import GHC.Conc (TVar (..), newTVarIO, readTVarIO)

data Holder (u :: UnliftedType) a = Holder (MutableArray# RealWorld u)
type role Holder representational phantom

newtype Wrapped (u :: UnliftedType) = Wrapped u

data Refs a = Refs
  { count :: !Int
  , refs :: !(Holder (MutVar# RealWorld a) (IORef a))
  , tvars :: !(Holder (TVar# RealWorld a) (TVar a))
  }

newHolder :: Int -> u -> IO (Holder u a)
newHolder (I# n) u = IO (\s -> case newArray# n u s of (# s', m #) -> (# s', Holder m #))

readHolder :: Holder u a -> Int -> (u -> b) -> IO b
readHolder (Holder m) (I# i) k = IO (\s -> case readArray# m i s of (# s', u #) -> (# s', k u #))

unwrap :: Wrapped (MutVar# RealWorld Int) -> IORef Int
unwrap (Wrapped v) = IORef (STRef v)

main :: IO ()
main = do
  IORef (STRef r) <- IO (\s -> case newMutVar# (42 :: Int) s of (# s', v #) -> (# s', IORef (STRef v) #))
  TVar t <- newTVarIO (7 :: Int)
  h <- newHolder 3 r
  ht <- newHolder 2 t
  let rs = Refs 3 h ht
  ref <- readHolder (refs rs) 2 (\v -> IORef (STRef v))
  tv <- readHolder (tvars rs) 1 TVar
  x <- IO (\s -> case ref of IORef (STRef v) -> readMutVar# v s)
  y <- readTVarIO tv
  z <- IO (\s -> case unwrap (Wrapped r) of IORef (STRef v) -> readMutVar# v s)
  print (count rs, x, y, z)
