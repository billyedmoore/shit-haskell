module Main where

import Text.Parsec
import Text.Parsec.Expr
import Text.Parsec.String (Parser)

sp :: Parser ()
sp = spaces

lexeme :: Parser a -> Parser a
lexeme p = p <* sp

sym :: String -> Parser String
sym s = lexeme (try (string s))

expr :: Parser Int
expr = buildExpressionParser table term
  where
    table =
      [ [ Prefix (negate <$ sym "-") ]
      , [ Infix ((^) <$ sym "^") AssocRight ]
      , [ Infix ((*) <$ sym "*") AssocLeft, Infix (div <$ sym "/") AssocLeft ]
      , [ Infix ((+) <$ sym "+") AssocLeft, Infix ((-) <$ sym "-") AssocLeft ]
      ]
    term = parens expr <|> (read <$> lexeme (many1 digit))
    parens p = sym "(" *> p <* sym ")"

run :: String -> Either String Int
run s = either (Left . const "parse-err") Right (parse (sp *> expr <* eof) "" s)

main :: IO ()
main = print (map run ["1 + 2 * 3", "(1 + 2) * 3", "2 ^ 3 ^ 2", "10 - 3 - 2", "-4 + 9", "1 + * 2"])
