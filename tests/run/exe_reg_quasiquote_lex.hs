{-# LANGUAGE QuasiQuotes #-}
-- Regression test for QuasiQuotes lexing when the quotation body contains non-Haskell syntax
-- such as Nix `''` multiline strings (nvfetcher NvFetcher.NixExpr failure).
module Main where

import QQ (str)

nixDrv :: String
nixDrv =
  [str|
    with import <nixpkgs> { };
    stdenv.mkDerivation {
      name = $drvName;
      src = $fetcherExpr;
      nativeBuildInputs = [ unzip ];
      dontBuild = true;
      installPhase = ''
        mkdir $$out
        cp -r * $$out
      '';
    }
  |]

main :: IO ()
main = do
  putStrLn nixDrv
  print [str||]
  print [str||bar|]
  print (id[str|hi|])
  let s = [str|
            ''unclosed "quote
          |] ++ "!"
  print s
