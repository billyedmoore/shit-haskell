module Main where
import Data.Functor.Identity (Identity)
import Text.Parsec
import Text.Parsec.Expr

type P = ParsecT String () Identity

expr :: P Int
expr = buildExpressionParser table term
  where
    term = (char '(' *> expr <* char ')') <|> (read <$> many1 digit)
    table =
      [ [Prefix (char '-' >> pure negate)]
      , [Infix (char '^' >> pure (^)) AssocRight]
      , [Infix (char '*' >> pure (*)) AssocLeft]
      , [Infix (char '+' >> pure (+)) AssocLeft, Infix (char '-' >> pure (-)) AssocLeft]
      ]

main :: IO ()
main = do
  print (parse (expr <* eof) "" "2+3*4")
  print (parse (expr <* eof) "" "2^3^2")
  print (parse (expr <* eof) "" "10-3-2")
  print (parse (expr <* eof) "" "-(2+3)*4")
