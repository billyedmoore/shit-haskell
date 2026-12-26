module Main where
import Text.Parsec

main :: IO ()
main = do
  let noTry = string "abc" <|> string "abd"
      withTry = try (string "abc") <|> string "abd"
  print (either (const "FAIL") id (parse noTry "" "abd"))
  print (either (const "FAIL") id (parse withTry "" "abd"))
  case parse (string "foo" >> char '!') "src.txt" "foo?" of
    Left err -> print (sourceName (errorPos err), sourceLine (errorPos err), sourceColumn (errorPos err))
    Right _  -> putStrLn "unexpected"
