module Main where
import Data.Binary.Get
import Data.Binary.Put
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL

main :: IO ()
main = do
  let bs = runPut (putWord16be 10 >> putWord16be 20 >> putWord16be 30)
      r1 = runGetOrFail (do
             a <- lookAhead getWord16be
             b <- isolate 4 ((,) <$> getWord16be <*> getWord16be)
             c <- getWord16be
             pure (a, b, c)) bs
  print (case r1 of Right (remBs, off, v) -> (BL.length remBs, off, v); Left _ -> (-1, -1, (0, (0, 0), 0)))
  let rFail = runGetOrFail (isolate 2 (getWord32be)) bs
  print (either (\(_, off, _) -> "ERR:" ++ show off) (const "OK") rFail)
  -- Incremental byte-by-byte feeding:
  let feed dec [] = pushEndOfInput dec
      feed dec (w:ws) = case dec of
        Partial f -> feed (f (Just (B.singleton w))) ws
        other     -> other
      inc = feed (runGetIncremental ((,,) <$> getWord16be <*> getWord16be <*> getWord16be)) (BL.unpack bs)
  print (case inc of Done _ off v -> (off, v); _ -> (-1, (0, 0, 0)))
