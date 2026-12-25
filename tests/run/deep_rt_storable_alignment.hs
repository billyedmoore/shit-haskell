module Main where

import Data.Int (Int16, Int32, Int64)
import Data.Word (Word64, Word8)
import Foreign.C.String (peekCStringLen, withCStringLen)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (Storable (..))

data PackedRec = PackedRec
  { prTag   :: !Word8
  , prShort :: !Int16
  , prI32   :: !Int32
  , prI64   :: !Int64
  , prW64   :: !Word64
  , prFlt   :: !Float
  , prDbl   :: !Double
  } deriving (Eq, Show)

instance Storable PackedRec where
  sizeOf _ = 40
  alignment _ = 8
  peek ptr = do
    t <- peekByteOff ptr 0
    s <- peekByteOff ptr 2
    i32 <- peekByteOff ptr 4
    i64 <- peekByteOff ptr 8
    w64 <- peekByteOff ptr 16
    flt <- peekByteOff ptr 24
    dbl <- peekByteOff ptr 32
    pure (PackedRec t s i32 i64 w64 flt dbl)
  poke ptr (PackedRec t s i32 i64 w64 flt dbl) = do
    pokeByteOff ptr 0 t
    pokeByteOff ptr 2 s
    pokeByteOff ptr 4 i32
    pokeByteOff ptr 8 i64
    pokeByteOff ptr 16 w64
    pokeByteOff ptr 24 flt
    pokeByteOff ptr 32 dbl

main :: IO ()
main = do
  let recs =
        [ PackedRec 1 (-300) 100000 (-9000000000) 0xDEADBEEFCAFEBABE 1.25 (-3.5)
        , PackedRec 255 32000 (-55555) 1234567890123 42 0.5 128.125
        , PackedRec 0 0 0 0 0 0.0 0.0
        ]
  roundTrip <- allocaArray 3 $ \arr -> do
    mapM_ (\(i, r) -> pokeElemOff arr i r) (zip [0 ..] recs)
    mapM (peekElemOff arr) [0, 1, 2]
  print (roundTrip == recs)
  mapM_ print roundTrip

  -- Verify exact byte-level layout on first record
  firstTag <- allocaArray 1 $ \p -> do
    poke p (head recs)
    b0 <- peek (castPtr p :: Ptr Word8)
    pure b0
  print firstTag

  -- withCStringLen / peekCStringLen including embedded NUL
  cstrRes <- withCStringLen "hello\0world" $ \csl@(_, len) -> do
    s <- peekCStringLen csl
    pure (len, s)
  print cstrRes
