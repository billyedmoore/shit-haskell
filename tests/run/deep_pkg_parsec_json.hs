module Main where

import Text.Parsec
import Text.Parsec.String (Parser)

data JVal
  = JNull
  | JBool Bool
  | JInt Int
  | JStr String
  | JArr [JVal]
  | JObj [(String, JVal)]
  deriving (Eq, Show)

ws :: Parser ()
ws = skipMany (oneOf " \t\n\r")

lexeme :: Parser a -> Parser a
lexeme p = p <* ws

jChar :: Parser Char
jChar = escaped <|> noneOf "\"\\"
  where
    escaped = char '\\' *> choice
      [ char '"'  *> pure '"'
      , char '\\' *> pure '\\'
      , char 'n'  *> pure '\n'
      , char 't'  *> pure '\t'
      ]

jStringRaw :: Parser String
jStringRaw = lexeme (between (char '"') (char '"') (many jChar))

jInt :: Parser JVal
jInt = lexeme $ do
  neg <- option "" (string "-")
  ds <- many1 digit
  pure (JInt (read (neg ++ ds)))

jNull :: Parser JVal
jNull = try (lexeme (string "null") *> pure JNull)

jBool :: Parser JVal
jBool =
  (try (lexeme (string "true")) *> pure (JBool True))
    <|> (try (lexeme (string "false")) *> pure (JBool False))

jArr :: Parser JVal
jArr = JArr <$> between (lexeme (char '[')) (lexeme (char ']')) (jVal `sepBy` lexeme (char ','))

jPair :: Parser (String, JVal)
jPair = do
  k <- jStringRaw
  _ <- lexeme (char ':')
  v <- jVal
  pure (k, v)

jObj :: Parser JVal
jObj = JObj <$> between (lexeme (char '{')) (lexeme (char '}')) (jPair `sepBy` lexeme (char ','))

jVal :: Parser JVal
jVal = jNull <|> jBool <|> jInt <|> (JStr <$> jStringRaw) <|> jArr <|> jObj

parseJson :: String -> Either String JVal
parseJson s = case parse (ws *> jVal <* eof) "json" s of
  Left err ->
    let pos = errorPos err
    in Left ("ERR@" ++ show (sourceLine pos) ++ ":" ++ show (sourceColumn pos))
  Right v -> Right v

main :: IO ()
main = do
  let samples =
        [ "null"
        , "true"
        , "false"
        , "-42"
        , "\"hello\\n\\\"world\\\"\\t\\\\\""
        , "[1, true, null, \"x\", [-5, 0]]"
        , "{\"name\": \"hsc\", \"ver\": 912, \"ok\": true, \"nested\": {\"arr\": [1, 2], \"empty\": {}}}"
        , "{\"broken\": [1, 2, ]}"
        , "[1, 2"
        ]
  mapM_ (print . parseJson) samples
