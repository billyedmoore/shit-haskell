module Main where
import Text.PrettyPrint

main :: IO ()
main = do
  let doc = text "let" <+> nest 2 (vcat [text "x = 1", text "y = 2"]) $$ text "in x + y"
      sepDoc = fsep (punctuate comma (map int [1..12]))
  putStrLn (render doc)
  putStrLn (renderStyle (style { lineLength = 20 }) sepDoc)
  putStrLn (renderStyle (style { mode = OneLineMode }) doc)
