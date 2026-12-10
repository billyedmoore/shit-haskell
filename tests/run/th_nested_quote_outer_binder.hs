{-# LANGUAGE TemplateHaskell #-}
-- A nested quotation under a splice names a variable the outer quotation binds
-- (string-interpolate's `[| proxyWrapper $ \proxy -> $(mkFinalize [| proxy |]) |]`).
import Interp
import Language.Haskell.TH

main :: IO ()
main = do
  putStrLn $(wrapped ["a", "b"])
  print ($(adder 5) 1)
  -- The same inside a top-level splice.
  print ($( [| \p -> $( [| p + 1 |] ) |] ) (41 :: Int))
