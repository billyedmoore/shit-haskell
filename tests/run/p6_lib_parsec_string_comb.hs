module Main where
import Text.Parsec
import Text.Parsec.String (Parser)

pPairs :: Parser [(String, Int)]
pPairs = sepBy pair (char ',' >> spaces) <* eof
  where
    pair = do
      k <- many1 letter
      _ <- char '='
      v <- read <$> many1 digit
      pure (k, v)

main :: IO ()
main = do
  print (parse pPairs "" "foo=10, bar=20, baz=30")
  print (either (const "ERR") (const "OK") (parse pPairs "" "foo=abc"))
