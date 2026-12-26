{-# LANGUAGE DeriveGeneric #-}
module Main where
import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import qualified Data.ByteString.Lazy as BL
import GHC.Generics (Generic)

data Msg = Msg { msgId :: !Word32, msgTag :: !String, msgVals :: ![Int] }
  deriving (Eq, Show, Generic)

instance Binary Msg

main :: IO ()
main = do
  let m = Msg 0xCAFEBABE "ping" [1, -2, 300, 0]
      bs = encode m
      m' = decode bs :: Msg
  print (m == m', BL.length bs)

  let raw = runPut (putWord16be 0x1234 >> putWord32le 0x01020304)
      parsed = runGetOrFail ((,) <$> getWord16be <*> getWord32le) raw
  print parsed
