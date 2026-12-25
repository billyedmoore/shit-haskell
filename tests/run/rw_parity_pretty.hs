module Main where

import Prelude hiding ((<>))
import Text.PrettyPrint

data JVal
  = JInt Int
  | JStr String
  | JArr [JVal]
  | JObj [(String, JVal)]

ppJVal :: JVal -> Doc
ppJVal (JInt n) = int n
ppJVal (JStr s) = doubleQuotes (text s)
ppJVal (JArr xs) =
  brackets (nest 2 (fsep (punctuate comma (map ppJVal xs))))
ppJVal (JObj kvs) =
  braces (nest 2 (sep (punctuate comma [doubleQuotes (text k) <> colon <+> ppJVal v | (k, v) <- kvs])))

main :: IO ()
main = do
  let doc =
        JObj
          [ ("name", JStr "widget")
          , ("counts", JArr [JInt 1, JInt 2, JInt 3, JInt 4, JInt 5])
          , ("meta", JObj [("active", JStr "yes"), ("tags", JArr [JStr "alpha", JStr "beta"])])
          ]
      d = ppJVal doc
  putStrLn (renderStyle style { lineLength = 80 } d)
  putStrLn "---"
  putStrLn (renderStyle style { lineLength = 24, ribbonsPerLine = 1.0 } d)
  putStrLn "---"
  let h = hang (text "header:") 4 (vcat [text "line1", nest 2 (hsep [text "a", text "b", text "c"]), cat [text "x", text "y"]])
  putStrLn (render h)
