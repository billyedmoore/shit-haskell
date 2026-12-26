{-# LANGUAGE DeriveGeneric #-}
module Main where

import Control.DeepSeq
import qualified Control.Exception as Exc
import Data.Binary
import Data.Binary.Get (Decoder(..), runGetIncremental)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Int (Int64)
import GHC.Generics (Generic)
import Text.Parsec
import qualified Text.Parsec.Expr as E
import qualified Text.PrettyPrint as PP

-- Covers binary (custom Binary + incremental chunked decode + decodeOrFail),
-- parsec (expression parser + stateful Parsec String Int), pretty (Doc layout),
-- and deepseq (Generic NFData + force catching embedded bottom).

data Packet = Packet Int String [Word16]
  deriving (Eq, Show, Generic)

instance Binary Packet
instance NFData Packet

-- Parsec arithmetic expression parser counting operator nodes in user state
type ArithP = Parsec String Int

exprP :: ArithP Int
exprP = E.buildExpressionParser table term
  where
    table =
      [ [E.Infix (binOp "*" (*)) E.AssocLeft]
      , [E.Infix (binOp "+" (+)) E.AssocLeft, E.Infix (binOp "-" (-)) E.AssocLeft]
      ]
    binOp sym op = do
      _ <- spaces >> string sym >> spaces
      modifyState (+ 1)
      pure op
    term = spaces *> (between (char '(') (char ')') exprP <|> (read <$> many1 digit)) <* spaces

prettyPacket :: Packet -> String
prettyPacket (Packet pid tag ws) = PP.renderStyle (PP.Style PP.PageMode 24 1.0) doc
  where
    doc = PP.hang (PP.text "Packet" PP.<+> PP.int pid PP.<+> PP.doubleQuotes (PP.text tag)) 2
            (PP.brackets (PP.fsep (PP.punctuate PP.comma (map (PP.int . fromIntegral) ws))))

main :: IO ()
main = do
  -- 1. Binary roundtrip + chunked incremental decoding + decodeOrFail
  let pkt = Packet 7 "sync" [100, 200, 300, 400]
      bs  = encode pkt
      chunks = [BS.take 5 (BSL.toStrict bs), BS.drop 5 (BSL.toStrict bs)]
      feed (Done _ _ x) _      = Just x
      feed (Partial k) (c:cs)  = feed (k (Just c)) cs
      feed (Partial k) []      = feed (k Nothing) []
      feed (Fail {}) _         = Nothing
  print (decode bs == pkt, feed (runGetIncremental get) chunks == Just pkt)
  print (case decodeOrFail (BSL.take 2 bs) :: Either (BSL.ByteString, Int64, String) (BSL.ByteString, Int64, Packet) of
           Left _ -> "truncated"; Right _ -> "ok")

  -- 2. Parsec expression parser + state
  let parsed = runParser ((,) <$> exprP <* eof <*> getState) 0 "<in>" "(2 + 3) * (10 - 4) + 1"
  print parsed
  print (case runParser exprP 0 "<bad>" "1 + * 2" of Left _ -> "parse-err"; Right _ -> "ok")

  -- 3. Pretty-printing
  putStrLn (prettyPacket pkt)

  -- 4. DeepSeq NFData catching lazy bottom inside nested field
  print (rnf pkt)
  let bad = Packet 1 "ok" [error "deep-boom"]
  res <- Exc.try (Exc.evaluate (force bad)) :: IO (Either Exc.ErrorCall Packet)
  print (case res of Left _ -> "caught-deep"; Right _ -> "unexpected")
