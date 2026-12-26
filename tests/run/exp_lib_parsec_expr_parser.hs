module Main where
import Text.Parsec
import Text.Parsec.Expr
import Text.Parsec.String (Parser)

spacesP :: Parser ()
spacesP = skipMany (char ' ')

tok :: Parser a -> Parser a
tok p = p <* spacesP

numP :: Parser Int
numP = read <$> tok (many1 digit)

exprP :: Parser Int
exprP = buildExpressionParser table term
  where
    term = (tok (char '(') *> exprP <* tok (char ')')) <|> numP
    table =
      [ [Prefix (negate <$ tok (char '-'))]
      , [Infix ((*) <$ tok (char '*')) AssocLeft]
      , [Infix ((+) <$ tok (char '+')) AssocLeft, Infix ((-) <$ tok (char '-')) AssocLeft]
      ]

parseExpr :: String -> Either String Int
parseExpr s = either (Left . show) Right (parse (spacesP *> exprP <* eof) "" s)

main :: IO ()
main = do
  print (parseExpr "1 + 2 * 3")
  print (parseExpr "(1 + 2) * (10 - 4)")
  print (parseExpr "-5 + 2 * -3")
  print (either (const "err") show (parseExpr "1 + * 2"))
