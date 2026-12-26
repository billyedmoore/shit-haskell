{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign
import Foreign.C.Types

data Vec2 = Vec2 !Int32 !Int32 deriving (Eq, Show)

instance Storable Vec2 where
  sizeOf _ = 8
  alignment _ = 4
  peek p = Vec2 <$> peekByteOff p 0 <*> peekByteOff p 4
  poke p (Vec2 x y) = pokeByteOff p 0 x >> pokeByteOff p 4 y

main :: IO ()
main = do
  fp <- mallocForeignPtrArray 3 :: IO (ForeignPtr Vec2)
  res <- withForeignPtr fp $ \p -> do
    pokeElemOff p 0 (Vec2 1 2)
    pokeElemOff p 1 (Vec2 3 4)
    pokeElemOff p 2 (Vec2 5 6)
    sequence [peekElemOff p 0, peekElemOff p 1, peekElemOff p 2]
  print res
