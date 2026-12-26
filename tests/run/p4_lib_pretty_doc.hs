module Main where

import Prelude hiding ((<>))
import Text.PrettyPrint

main :: IO ()
main = do
  let items = punctuate comma (map int [1..5])
      doc1 = brackets (hsep items)
      doc2 = hang (text "let") 2 (vcat [text "x = 1", text "y = 2"])
      doc3 = renderStyle (style { lineLength = 15, ribbonsPerLine = 1.0 })
               (braces (fsep (map text ["alpha", "beta", "gamma", "delta"])))
  putStrLn (render doc1)
  putStrLn (render doc2)
  putStrLn doc3
