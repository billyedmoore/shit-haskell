module Main where
import Text.Parsec
import Text.Parsec.Perm

pFlags :: Parsec String () (Bool, Int, String)
pFlags = permute $ (,,)
  <$?> (False, char 'a' >> pure True)
  <|?> (0, char 'b' *> (read <$> many1 digit))
  <||> (char 'c' *> many1 letter)

main :: IO ()
main = do
  print (parse (pFlags <* eof) "" "cxyz")
  print (parse (pFlags <* eof) "" "b12acfoo")
  print (parse (pFlags <* eof) "" "cbara99" )
  print (parse (pFlags <* eof) "" "acbar b7")
