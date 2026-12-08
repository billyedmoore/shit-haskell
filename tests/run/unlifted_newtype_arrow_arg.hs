{-# LANGUAGE UnliftedNewtypes, MagicHash, UnboxedTuples, RoleAnnotations #-}
-- primitive-unlifted: an unlifted newtype's parameter is used as a function argument
-- (`a -> State# s -> ...`), which only needs `a :: TYPE r`, not `a :: Type`.
import GHC.Exts
import GHC.IO (IO (..))
import Data.Coerce (coerce)

newtype MArr# s (a :: UnliftedType) = MArr# (MutableArray# s a)
type role MArr# nominal representational

newArr# :: Int# -> a -> State# s -> (# State# s, MArr# s a #)
newArr# sz a s = coerce (newArray# sz a s)

readArr# :: MArr# s a -> Int# -> State# s -> (# State# s, a #)
readArr# (MArr# m) i s = readArray# m i s

sizeArr# :: MArr# s a -> Int#
sizeArr# (MArr# m) = sizeofMutableArray# m

main :: IO ()
main = do
  n <- IO (\s -> case newByteArray# 8# s of
    (# s1, ba #) -> case newArr# 5# ba s1 of
      (# s2, arr #) -> case readArr# arr 3# s2 of
        (# s3, ba' #) -> (# s3, I# (sizeArr# arr) #))
  print n
