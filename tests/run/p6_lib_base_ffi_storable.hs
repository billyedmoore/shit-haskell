module Main where
import Data.Int
import Data.Word
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable

data Rec = Rec Int32 Word16 Word8 deriving (Show, Eq)

instance Storable Rec where
  sizeOf _ = 8
  alignment _ = 4
  peek p = Rec <$> peekByteOff p 0 <*> peekByteOff p 4 <*> peekByteOff p 6
  poke p (Rec a b c) = pokeByteOff p 0 a >> pokeByteOff p 4 b >> pokeByteOff p 6 c

main :: IO ()
main = do
  print (sizeOf (0 :: Int64), alignment (0 :: Int64), sizeOf (0 :: Double))
  alloca $ \p -> do
    poke p (Rec (-123456) 0x1234 0xab)
    r <- peek p
    print r
