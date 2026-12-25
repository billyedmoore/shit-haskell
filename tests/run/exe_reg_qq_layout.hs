{-# LANGUAGE QuasiQuotes #-}
-- Regression test for layout after a multiline QuasiQuote whose closing `|]` sits at a lower
-- column than the enclosing `do`/`let` layout block (yesod-core Yesod.Core.Handler pattern).
module Main where

import QQ (str)

render :: String -> IO String
render s = pure ("rendered:" ++ show (length (lines s)))

redirectToPost :: String -> IO String
redirectToPost url = do
    let header = "POST " ++ url
    out <- render [str|
$newline never
$doctype 5
<html>
    <body>
        <script>
          window.onload = function() { document.getElementById('form').submit(); };
|] >>= \r -> pure (header ++ " -> " ++ r)
    let inline = [str|
col1
|] ++ "!"
    pure (out ++ " | " ++ inline)

main :: IO ()
main = do
    res <- redirectToPost "/submit"
    putStrLn res
