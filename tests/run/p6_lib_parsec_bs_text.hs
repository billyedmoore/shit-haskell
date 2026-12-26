{-# LANGUAGE FlexibleContexts #-}
module Main where
import qualified Data.ByteString.Char8 as BS
import qualified Data.Text as T
import Text.Parsec
import qualified Text.Parsec.ByteString as PBS
import qualified Text.Parsec.Text as PT

pWords :: Stream s m Char => ParsecT s u m [String]
pWords = sepBy1 (many1 letter) (many1 space) <* eof

main :: IO ()
main = do
  print (parse (pWords :: PBS.Parser [String]) "" (BS.pack "alpha beta gamma"))
  print (parse (pWords :: PT.Parser [String]) "" (T.pack "one two three"))
