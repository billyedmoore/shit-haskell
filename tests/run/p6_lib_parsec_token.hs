module Main where
import Text.Parsec
import Text.Parsec.Language (emptyDef)
import qualified Text.Parsec.Token as Tok

lexer :: Tok.TokenParser ()
lexer = Tok.makeTokenParser emptyDef
  { Tok.commentLine = "--"
  , Tok.reservedNames = ["let", "in"]
  }

pDecl :: Parsec String () (String, Integer)
pDecl = do
  Tok.whiteSpace lexer
  Tok.reserved lexer "let"
  name <- Tok.identifier lexer
  _ <- Tok.symbol lexer "="
  val <- Tok.integer lexer
  eof
  pure (name, val)

main :: IO ()
main = do
  print (parse pDecl "" "  -- comment\n  let answer = 42 ")
  print (either (const "ERR") (const "OK") (parse pDecl "" "let in = 1"))
