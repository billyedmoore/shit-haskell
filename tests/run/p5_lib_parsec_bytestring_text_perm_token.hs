{-# LANGUAGE FlexibleContexts, OverloadedStrings #-}
module Main (main) where

import Data.Functor.Identity (Identity)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as BSL
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Text.Parsec
import qualified Text.Parsec.ByteString as PBS
import qualified Text.Parsec.ByteString.Lazy as PBSL
import qualified Text.Parsec.Text as PT
import qualified Text.Parsec.Text.Lazy as PTL
import Text.Parsec.Perm (permute, (<$$>), (<||>), (<$?>), (<|?>))
import Text.Parsec.Expr (Assoc(..), Operator(..), buildExpressionParser)
import Text.Parsec.Language (haskellDef)
import qualified Text.Parsec.Token as Tok

lexer :: Tok.TokenParser ()
lexer = Tok.makeTokenParser haskellDef

-- Expression parser with precedence & associativity
exprP :: Parsec String () Int
exprP = buildExpressionParser table term
  where
    term = Tok.parens lexer exprP
       <|> fromInteger <$> Tok.natural lexer
    table =
      [ [ Prefix (Tok.reservedOp lexer "-" >> pure negate) ]
      , [ Infix (Tok.reservedOp lexer "*" >> pure (*)) AssocLeft ]
      , [ Infix (Tok.reservedOp lexer "+" >> pure (+)) AssocLeft
        , Infix (Tok.reservedOp lexer "-" >> pure (-)) AssocLeft
        ]
      ]

-- Permutation parser: optional 'a', required 'b', optional 'c' in any order
permP :: Parsec String () (Char, Char, Char)
permP = permute ((\a b c -> (a, b, c))
  <$?> ('_', char 'a')
  <||> char 'b'
  <|?> ('_', char 'c')) <* eof

main :: IO ()
main = do
  -- ByteString, Lazy ByteString, Text, Lazy Text parsers
  let pWord :: Stream s Identity Char => Parsec s () (String, String)
      pWord = (,) <$> many1 letter <*> (char '=' *> many1 digit <* eof)
  print (parse (pWord :: PBS.Parser (String, String)) "" (BS.pack "key=123"))
  print (parse (pWord :: PBSL.Parser (String, String)) "" (BSL.fromChunks ["val", "=45", "6"]))
  print (parse (pWord :: PT.Parser (String, String)) "" ("abc=789" :: T.Text))
  print (parse (pWord :: PTL.Parser (String, String)) "" (TL.fromChunks ["xy", "=42"]))

  -- Permutations
  print (parse permP "" "cba")
  print (parse permP "" "bc")
  print (parse permP "" "ab")

  -- TokenParser + Expr
  print (parse (Tok.whiteSpace lexer *> exprP <* eof) "" "10 - 2 * (3 + -4) + 5")
  print (parse (Tok.commaSep lexer (Tok.identifier lexer) <* eof) "" "foo, bar, baz")
  print (parse (Tok.stringLiteral lexer <* eof) "" "\"hi\\nworld\"")
