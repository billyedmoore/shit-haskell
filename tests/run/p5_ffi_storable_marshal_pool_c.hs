module Main (main) where

import Control.Exception (IOException, try)
import Data.Int (Int8, Int64)
import Data.Word (Word16)
import Foreign.C.Error
import Foreign.C.String
import Foreign.Marshal.Alloc
import Foreign.Marshal.Array
import Foreign.Marshal.Error
import Foreign.Marshal.Pool
import Foreign.Marshal.Utils
import Foreign.Ptr
import Foreign.Storable

-- Custom Storable struct with mixed alignment & padding:
-- offset 0: Int8 (1B), padding 7B, offset 8: Int64 (8B), offset 16: Word16 (2B), padding 6B, offset 24: Double (8B)
data Packet = Packet !Int8 !Int64 !Word16 !Double deriving (Eq, Show)

instance Storable Packet where
  sizeOf _ = 32
  alignment _ = 8
  peek p = do
    a <- peekByteOff p 0
    b <- peekByteOff p 8
    c <- peekByteOff p 16
    d <- peekByteOff p 24
    pure (Packet a b c d)
  poke p (Packet a b c d) = do
    pokeByteOff p 0 a
    pokeByteOff p 8 b
    pokeByteOff p 16 c
    pokeByteOff p 24 d

main :: IO ()
main = do
  -- Storable custom struct + allocaBytesAligned
  let pkt = Packet (-42) 1234567890123 65001 3.5
  pkt' <- alloca $ \p -> poke p pkt >> peek p
  print (pkt == pkt', pkt')
  alignedOk <- allocaBytesAligned 64 16 $ \p -> do
    poke p pkt
    v <- peek p
    pure (v == pkt && ptrToIntPtr p `mod` 16 == 0)
  print alignedOk

  -- mallocBytes / reallocBytes / free
  buf <- mallocBytes 16 :: IO (Ptr Int64)
  pokeElemOff buf 0 111
  pokeElemOff buf 1 222
  buf2 <- reallocBytes buf 32
  pokeElemOff buf2 2 333
  pokeElemOff buf2 3 444
  xs <- peekArray 4 buf2
  free buf2
  print xs

  -- Marshal.Array: withArrayLen, copyArray, overlapping moveArray
  moved <- withArrayLen ([10, 20, 30, 40, 50, 60] :: [Int64]) $ \n p -> do
    -- Overlap copy: move elements [0..3] to [2..5]
    moveArray (advancePtr p 2) p 4
    peekArray n p
  print moved

  -- Marshal.Pool
  poolRes <- withPool $ \pool -> do
    p1 <- pooledNew pool (99 :: Int64)
    p2 <- pooledNewArray pool ([1, 2, 3, 4] :: [Int64])
    v1 <- peek p1
    vs <- peekArray 4 p2
    pure (v1, vs)
  print poolRes

  -- Marshal.Utils + Marshal.Error
  u1 <- with (77 :: Int64) peek
  u2 <- maybeWith with (Just (88 :: Int64)) (maybePeek peek)
  u3 <- maybeWith with (Nothing :: Maybe Int64) (maybePeek peek)
  print (u1, u2, u3, fromBool True :: Int, toBool (0 :: Int), toBool (5 :: Int))
  e1 <- try @IOException $ throwIf (< 0) (const "neg") (pure (-1 :: Int))
  e2 <- try @IOException $ throwIfNull "null!" (pure nullPtr)
  ok <- throwIfNeg (const "neg") (pure (42 :: Int))
  print (either (const "err") show e1, either (const "err") (const "ok") e2, ok)

  -- C.String + C.Error
  cs1 <- withCString "hello-ffi" peekCString
  cs2 <- withCStringLen "abc\0def" peekCStringLen
  cs3 <- withCAString "ascii-123" peekCAString
  print (cs1, cs2, cs3)
  resetErrno
  er <- getErrno
  print (er == eOK, eNOENT /= eOK)
