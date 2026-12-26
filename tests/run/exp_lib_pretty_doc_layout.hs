module Main where
import Text.PrettyPrint

doc :: Doc
doc = hang (text "let") 4 (vcat [text "x = 1", text "y = 2"])
   $$ (text "in" <+> sep (map (text . show) [1..8 :: Int]))

main :: IO ()
main = do
  putStrLn (renderStyle (Style PageMode 40 1.5) doc)
  putStrLn "---"
  putStrLn (renderStyle (Style PageMode 12 1.5) doc)
