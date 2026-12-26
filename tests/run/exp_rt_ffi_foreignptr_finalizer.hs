module Main where
import Foreign
import Foreign.C.Types

data PairC = PairC !Int32 !Int32 deriving (Eq, Show)

instance Storable PairC where
  sizeOf _ = 8
  alignment _ = 4
  peek p = PairC <$> peekByteOff p 0 <*> peekByteOff p 4
  poke p (PairC a b) = pokeByteOff p 0 a >> pokeByteOff p 4 b

main :: IO ()
main = do
  fp <- mallocForeignPtrBytes (sizeOf (undefined :: PairC) * 3)
  withForeignPtr fp $ \ptr -> do
    pokeElemOff ptr 0 (PairC 1 2)
    pokeElemOff ptr 1 (PairC (-5) 10)
    pokeElemOff ptr 2 (PairC 100 200)
    xs <- peekArray 3 ptr
    print xs
