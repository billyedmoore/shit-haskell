module Main where
import Text.ParserCombinators.ReadP
import Text.Read (readEither, readMaybe)

csvP :: ReadP [String]
csvP = sepBy (munch1 (/= ',')) (char ',') <* eof

exprP :: ReadP Int
exprP = chainl1 term (char '+' >> pure (+))
  where
    term = read <$> munch1 (\c -> c >= '0' && c <= '9')

main :: IO ()
main = do
  print (readMaybe "42" :: Maybe Int, readMaybe "nope" :: Maybe Int)
  print (readEither "[1,2,3]" :: Either String [Int])
  print (readP_to_S csvP "a,bb,ccc")
  print (readP_to_S (exprP <* eof) "10+20+12")
  let biased = (string "ab" <++ string "a") <* eof
  print (readP_to_S biased "ab", readP_to_S biased "a")
