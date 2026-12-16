#!/usr/bin/env python3
"""Real-world program benchmark: build Hackage programs with hsc and with GHC, run both on real
inputs, check that they agree, and compare both runtime and compile time (with phase details).

The programs and their inputs are downloaded when this runs (pinned versions, checked against
SHA-256 sums), never stored in the repository:

  shellcheck    ShellCheck from Hackage, linting real shell scripts (neofetch, nvm.sh)
  pandoc        Pandoc from Hackage, converting Pandoc's MANUAL.txt to HTML5, LaTeX, RST, and JSON
  ghc           GHC 9.12.2 parser (ghc-lib-parser), parsing and pretty-printing real GHC compiler modules
  ghc-compiler  Full 821-module GHC 9.12.2 compiler (ghc-lib), running Core -O1 and x86_64 NCG codegen
  happy         Happy 2.1.7 LALR(1) parser generator on GHC 9.12.2's Parser.y
  alex          Alex 3.5.4.2 NFA/DFA lexer generator on GHC 9.12.2's Lexer.x
  aeson         Aeson 2.2 JSON strict decode, AST transform, and Builder encode on real JSON corpora

Each program is built with `cabal build` twice in its own store: with GHC (`-w ghc`) and with hsc
through its ghc shims (`hsc --install-ghc-shims`, `HSC_NATIVE=1`), at the optimisation level
given (cabal's default is -O1). Timed runs alternate between the two builds; stdout, stderr and
exit status must be identical.

  tools/realworld.py --hsc target/release/hsc --work target/realworld [--summary FILE]

Writes `times.json` and `report.md` to the work directory; `--summary` appends the report to a
file too (a CI step summary).
"""

import argparse
import glob
import hashlib
import json
import math
import os
from pathlib import Path
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
import urllib.request

TOOLS_DIR = Path(__file__).resolve().parent
if str(TOOLS_DIR) not in sys.path:
    sys.path.insert(0, str(TOOLS_DIR))

import timing_parse

GHC_PARSE_BENCH_CABAL = """\
cabal-version: 3.0
name:          ghc-parse-bench
version:       0.1.0.0
build-type:    Simple

executable ghc-parse-bench
  main-is:          Main.hs
  default-language: Haskell2010
  build-depends:
    base >= 4.19 && < 5,
    ghc-lib-parser == 9.12.2.20250421
"""

GHC_PARSE_BENCH_MAIN = """\
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Data.Bits (xor)
import Data.Char (ord)
import Data.Word (Word64)
import Numeric (showHex)
import System.Environment (getArgs)
import System.Exit (die)

import qualified GHC.Data.EnumSet as EnumSet
import GHC.Data.FastString (mkFastString)
import GHC.Data.StringBuffer (StringBuffer, hGetStringBuffer, len)
import GHC.Driver.Session (Language (GHC2021), languageExtensions)
import GHC.Hs (HsModule (..))
import qualified GHC.LanguageExtensions as LangExt
import GHC.Parser (parseModule)
import GHC.Parser.Lexer
  ( PState (..)
  , ParseResult (..)
  , ParserOpts
  , initParserState
  , mkParserOpts
  , unP
  )
import GHC.Types.Error (isEmptyMessages)
import GHC.Types.SrcLoc (mkRealSrcLoc, unLoc)
import GHC.Utils.Error (emptyDiagOpts)
import GHC.Utils.Outputable (defaultSDocContext, ppr, renderWithContext)

defaultExts :: EnumSet.EnumSet LangExt.Extension
defaultExts = EnumSet.fromList $
  languageExtensions (Just GHC2021) ++
  [ LangExt.LambdaCase
  , LangExt.MultiWayIf
  , LangExt.ViewPatterns
  , LangExt.PatternSynonyms
  , LangExt.UnboxedTuples
  , LangExt.MonadComprehensions
  , LangExt.RecordWildCards
  , LangExt.TypeFamilies
  , LangExt.DataKinds
  , LangExt.GADTs
  , LangExt.MagicHash
  , LangExt.BangPatterns
  , LangExt.BlockArguments
  , LangExt.OverloadedStrings
  , LangExt.InstanceSigs
  , LangExt.AllowAmbiguousTypes
  , LangExt.UndecidableInstances
  , LangExt.DeriveGeneric
  , LangExt.DeriveFunctor
  , LangExt.DeriveDataTypeable
  , LangExt.DerivingStrategies
  , LangExt.GeneralizedNewtypeDeriving
  , LangExt.RankNTypes
  , LangExt.TypeApplications
  , LangExt.ScopedTypeVariables
  , LangExt.FlexibleContexts
  , LangExt.FlexibleInstances
  , LangExt.KindSignatures
  , LangExt.NamedFieldPuns
  ]

parserOpts :: ParserOpts
parserOpts = mkParserOpts defaultExts emptyDiagOpts [] False False False True

fnv64 :: Word64 -> String -> (Int, Word64)
fnv64 = go 0
  where
    go !n !h [] = (n, h)
    go !n !h (c : cs) =
      let !h' = (h `xor` fromIntegral (ord c)) * 1099511628211
      in go (n + 1) h' cs

parseOne :: Bool -> (FilePath, StringBuffer) -> Either String (Int, Int, Int, Int, Word64)
parseOne doPpr (path, buf) =
  let loc = mkRealSrcLoc (mkFastString path) 1 1
      pst0 = initParserState parserOpts buf loc
  in case unP parseModule pst0 of
       PFailed _ -> Left ("parse failed: " ++ path)
       POk pst lmod
         | not (isEmptyMessages (errors pst)) -> Left ("parse errors: " ++ path)
         | otherwise ->
             let m = unLoc lmod
                 !decls = length (hsmodDecls m)
                 !imports = length (hsmodImports m)
                 !bytes = len buf
             in if doPpr
                  then
                    let rendered = renderWithContext defaultSDocContext (ppr m)
                        (!pprBytes, !h) = fnv64 14695981039346656037 rendered
                    in Right (decls, imports, bytes, pprBytes, h)
                  else Right (decls, imports, bytes, 0, 0)

runAll :: Bool -> Int -> [(FilePath, StringBuffer)] -> Either String (Int, Int, Int, Int, Int, Word64)
runAll doPpr iters files = go iters 0 0 0 0 0 14695981039346656037
  where
    go 0 !nf !nd !ni !nb !np !nh = Right (nf, nd, ni, nb, np, nh)
    go !k !nf !nd !ni !nb !np !nh =
      case stepFiles nf nd ni nb np nh files of
        Left err -> Left err
        Right (!nf', !nd', !ni', !nb', !np', !nh') ->
          go (k - 1) nf' nd' ni' nb' np' nh'

    stepFiles !nf !nd !ni !nb !np !nh [] = Right (nf, nd, ni, nb, np, nh)
    stepFiles !nf !nd !ni !nb !np !nh (f : fs) =
      case parseOne doPpr f of
        Left err -> Left err
        Right (!d, !i, !b, !p, !h) ->
          let !nh' = (nh `xor` h) * 1099511628211
          in stepFiles (nf + 1) (nd + d) (ni + i) (nb + b) (np + p) nh' fs

main :: IO ()
main = do
  args <- getArgs
  (doPpr, itersStr, paths) <- case args of
    ("parse" : n : ps@(_ : _)) -> pure (False, n, ps)
    ("ppr"   : n : ps@(_ : _)) -> pure (True,  n, ps)
    _ -> die "usage: ghc-parse-bench (parse|ppr) <iters> <file>..."
  iters <- case reads itersStr of
    [(n, "")] | n > 0 -> pure n
    _ -> die ("invalid iteration count: " ++ itersStr)
  files <- mapM (\\p -> do buf <- hGetStringBuffer p; pure (p, buf)) paths
  case runAll doPpr iters files of
    Left err -> die err
    Right (nf, nd, ni, nb, np, nh)
      | doPpr ->
          putStrLn $
            "files=" ++ show nf
            ++ " decls=" ++ show nd
            ++ " imports=" ++ show ni
            ++ " bytes=" ++ show nb
            ++ " ppr_bytes=" ++ show np
            ++ " hash=" ++ showHex nh ""
      | otherwise ->
          putStrLn $
            "files=" ++ show nf
            ++ " decls=" ++ show nd
            ++ " imports=" ++ show ni
            ++ " bytes=" ++ show nb
"""

GHC_COMPILE_BENCH_CABAL = """\
cabal-version: 3.0
name:          ghc-compile-bench
version:       0.1.0.0
build-type:    Simple

executable ghc-compile-bench
  main-is:          Main.hs
  default-language: Haskell2010
  build-depends:
    base >= 4.19 && < 5,
    bytestring,
    directory,
    ghc-lib == 9.12.2.20250421
"""

GHC_COMPILE_BENCH_MAIN = """\
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Control.Exception (IOException, catch, finally)
import Control.Monad.IO.Class (liftIO)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.Char (ord)
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hClose, openTempFile)

import GHC
  ( DynFlags (..)
  , Ghc
  , GhcLink (..)
  , ModSummary (..)
  , depanal
  , getLogger
  , getSession
  , getSessionDynFlags
  , guessTarget
  , mgModSummaries
  , parseDynamicFlags
  , runGhc
  , setSessionDynFlags
  , setTargets
  , setTopSessionDynFlags
  )
import GHC.Core (CoreBind)
import GHC.Core.Opt.Pipeline (core2core)
import GHC.Core.Ppr (pprCoreBindings)
import GHC.Core.Stats (CoreStats (..), coreBindsStats)
import qualified GHC.Data.ShortText as ST
import GHC.Driver.Backend (ncgBackend, noBackend)
import GHC.Driver.Env (HscEnv (..), hscSetFlags, hsc_units)
import GHC.Driver.Main (hscDesugar, hscGenHardCode, hscParse, hscTidy, hscTypecheckRename)
import GHC.Driver.Monad (modifySession)
import GHC.Driver.Session (targetPlatform, updOptLevel, updatePlatformConstants)
import GHC.Platform (PlatformConstants, platform_constants)
import GHC.Platform.Constants (parseConstantsHeader)
import GHC.Types.SrcLoc (noLoc)
import GHC.Unit.Env (HomeUnitEnv (..), UnitEnv (..), ue_updateHomeUnitEnv)
import GHC.Unit.Module.ModGuts (CgGuts (..))
import GHC.Unit.State (lookupUnitId, unitIncludeDirs)
import GHC.Unit.Types (rtsUnitId)
import GHC.Utils.Outputable (SDocContext (..), defaultSDocContext, renderWithContext)

-- ghc-lib-parser renames DerivedConstants.h -> GhclibDerivedConstants.h in
-- GHC.Platform.lookupPlatformConstants, so initUnits leaves platform_constants
-- as Nothing against a real GHC libdir; parse the RTS DerivedConstants.h here.
findDerivedConstants :: [FilePath] -> IO (Maybe PlatformConstants)
findDerivedConstants [] = pure Nothing
findDerivedConstants (d : ds) = do
  let p = d ++ "/DerivedConstants.h"
  exists <- doesFileExist p
  if exists
    then Just <$> parseConstantsHeader p
    else findDerivedConstants ds

ensurePlatformConstants :: Ghc ()
ensurePlatformConstants = do
  hsc_env <- getSession
  let dflags = hsc_dflags hsc_env
  case platform_constants (targetPlatform dflags) of
    Just _ -> pure ()
    Nothing -> do
      let dirs = case lookupUnitId (hsc_units hsc_env) rtsUnitId of
            Just info -> map ST.unpack (unitIncludeDirs info)
            Nothing   -> []
      mc <- liftIO $ findDerivedConstants dirs
      case mc of
        Nothing -> liftIO $ die "DerivedConstants.h not found in RTS include-dirs"
        Just pc -> do
          dflags' <- liftIO $ updatePlatformConstants dflags (Just pc)
          let uid = homeUnitId_ dflags'
              ue0 = hsc_unit_env hsc_env
              ue1 = ue_updateHomeUnitEnv (\\hue -> hue { homeUnitEnv_dflags = dflags' }) uid ue0
              ue2 = ue1 { ue_platform = targetPlatform dflags' }
          modifySession (\\h -> h { hsc_unit_env = ue2 })
          setTopSessionDynFlags dflags'

removeIfExists :: FilePath -> IO ()
removeIfExists p = catch (removeFile p) (\\e -> let _ = e :: IOException in pure ())

fnvStr :: Word64 -> String -> (Int, Word64)
fnvStr = go 0
  where
    go !n !h [] = (n, h)
    go !n !h (c : cs) =
      let !h' = (h `xor` fromIntegral (ord c)) * 1099511628211
      in go (n + 1) h' cs

fnvBS :: Word64 -> BS.ByteString -> (Int, Word64)
fnvBS h0 bs = (BS.length bs, BS.foldl' step h0 bs)
  where
    step !h !b = (h `xor` fromIntegral b) * 1099511628211

compileSummary :: Bool -> FilePath -> ModSummary -> Ghc (Int, Int, Int, Int, Word64)
compileSummary doAsm tmpDir ms = do
  hsc_env0 <- getSession
  let hsc_env = hscSetFlags (ms_hspp_opts ms) hsc_env0
  parsed <- liftIO $ hscParse hsc_env ms
  (tc_gbl, _) <- liftIO $ hscTypecheckRename hsc_env ms parsed
  desugared <- liftIO $ hscDesugar hsc_env ms tc_gbl
  opt_guts <- liftIO $ core2core hsc_env desugared
  (cg_guts, _) <- liftIO $ hscTidy hsc_env opt_guts
  let binds :: [CoreBind]
      binds = cg_binds cg_guts
      !nBinds = length binds
      !stats = coreBindsStats binds
      !terms = cs_tm stats
      !coercions = cs_co stats
  if doAsm
    then liftIO $ do
      (asmPath, h) <- openTempFile tmpDir "ghc-bench.s"
      hClose h
      bs <-
        (do (outPath, _, _, _, _) <- hscGenHardCode hsc_env cg_guts (ms_location ms) asmPath
            BS.readFile outPath `finally` (if outPath /= asmPath then removeIfExists outPath else pure ()))
          `finally` removeIfExists asmPath
      let (!nBytes, !hash) = fnvBS 14695981039346656037 bs
      pure (nBinds, terms, coercions, nBytes, hash)
    else do
      let ctx = defaultSDocContext { sdocSuppressUniques = True }
          rendered = renderWithContext ctx (pprCoreBindings binds)
          (!nBytes, !hash) = fnvStr 14695981039346656037 rendered
      pure (nBinds, terms, coercions, nBytes, hash)

compileFile :: Bool -> FilePath -> FilePath -> Ghc (Int, Int, Int, Int, Int, Word64)
compileFile doAsm tmpDir path = do
  target <- guessTarget path Nothing Nothing
  setTargets [target]
  modGraph <- depanal [] False
  go 0 0 0 0 0 14695981039346656037 (mgModSummaries modGraph)
  where
    go !nm !nb !nt !nc !nby !nh [] = pure (nm, nb, nt, nc, nby, nh)
    go !nm !nb !nt !nc !nby !nh (ms : rest) = do
      (!b, !t, !c, !by, !h) <- compileSummary doAsm tmpDir ms
      let !nh' = (nh `xor` h) * 1099511628211
      go (nm + 1) (nb + b) (nt + t) (nc + c) (nby + by) nh' rest

runFiles :: Bool -> FilePath -> [FilePath] -> Ghc (Int, Int, Int, Int, Int, Word64)
runFiles doAsm tmpDir = go 0 0 0 0 0 14695981039346656037
  where
    go !nm !nb !nt !nc !nby !nh [] = pure (nm, nb, nt, nc, nby, nh)
    go !nm !nb !nt !nc !nby !nh (p : ps) = do
      (!m, !b, !t, !c, !by, !h) <- compileFile doAsm tmpDir p
      let !nh' = (nh `xor` h) * 1099511628211
      go (nm + m) (nb + b) (nt + t) (nc + c) (nby + by) nh' ps

main :: IO ()
main = do
  args <- getArgs
  (doAsm, libdir, itersStr, paths) <- case args of
    ("core" : ld : n : ps@(_ : _)) -> pure (False, ld, n, ps)
    ("asm"  : ld : n : ps@(_ : _)) -> pure (True,  ld, n, ps)
    _ -> die "usage: ghc-compile-bench (core|asm) <libdir> <iters> <file>..."
  iters <- case reads itersStr of
    [(n, "")] | n > 0 -> pure n
    _ -> die ("invalid iteration count: " ++ itersStr)
  tmpDir <- getTemporaryDirectory
  (nm, nb, nt, nc, nby, nh) <- runGhc (Just libdir) $ do
    dflags0 <- getSessionDynFlags
    logger <- getLogger
    let pkgArgs = map noLoc ["-fobject-determinism", "-package", "containers", "-package", "array", "-package", "mtl"]
    (dflags1, _, _) <- parseDynamicFlags logger dflags0 pkgArgs
    let dflags2 = updOptLevel 1 $ dflags1
          { backend = if doAsm then ncgBackend else noBackend
          , ghcLink = NoLink
          }
    _ <- setSessionDynFlags dflags2
    ensurePlatformConstants
    let loop 0 !m !b !t !c !by !h = pure (m, b, t, c, by, h)
        loop !k !m !b !t !c !by !h = do
          (!m1, !b1, !t1, !c1, !by1, !h1) <- runFiles doAsm tmpDir paths
          let !h' = (h `xor` h1) * 1099511628211
          loop (k - 1) (m + m1) (b + b1) (t + t1) (c + c1) (by + by1) h'
    loop iters 0 0 0 0 0 14695981039346656037
  putStrLn $
    "mods=" ++ show nm
    ++ " binds=" ++ show nb
    ++ " terms=" ++ show nt
    ++ " co=" ++ show nc
    ++ " bytes=" ++ show nby
    ++ " hash=" ++ showHex nh ""
"""

AESON_BENCH_CABAL = """\
cabal-version: 3.0
name:          aeson-bench
version:       0.1.0.0
build-type:    Simple

executable aeson-bench
  main-is:          Main.hs
  default-language: Haskell2010
  build-depends:
    base >= 4.19 && < 5,
    aeson >= 2.2.3.0 && < 2.3,
    bytestring,
    scientific,
    text,
    vector
"""

AESON_BENCH_MAIN = """\
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.Encoding as E
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (ord)
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Scientific (Scientific, base10Exponent, coefficient, scientific)
import qualified Data.Text as T
import qualified Data.Vector as V
import Data.Word (Word64)
import Numeric (showHex)
import System.Environment (getArgs)
import System.Exit (die)

fnvStep :: Word64 -> Word64 -> Word64
fnvStep !h !v = (h `xor` v) * 1099511628211

fnvText :: Word64 -> T.Text -> Word64
fnvText = T.foldl' (\\h c -> fnvStep h (fromIntegral (ord c)))

fnvLBS :: Word64 -> LBS.ByteString -> (Int, Word64)
fnvLBS h0 lbs =
  LBS.foldlChunks
    (\\(!n, !h) bs -> (n + BS.length bs, BS.foldl' (\\a b -> fnvStep a (fromIntegral b)) h bs))
    (0, h0)
    lbs

walkVal :: Value -> (Int, Word64) -> (Int, Word64)
walkVal Null (!n, !h) = (n + 1, fnvStep h 1)
walkVal (Bool b) (!n, !h) = (n + 1, fnvStep h (if b then 3 else 2))
walkVal (Number s) (!n, !h) =
  let !c = fromIntegral (coefficient s) :: Word64
      !e = fromIntegral (base10Exponent s) :: Word64
  in (n + 1, fnvStep (fnvStep h c) e)
walkVal (String t) (!n, !h) = (n + 1, fnvText (fnvStep h 4) t)
walkVal (Array v) (!n, !h) =
  V.foldl' (\\acc el -> walkVal el acc) (n + 1, fnvStep h (fromIntegral (V.length v))) v
walkVal (Object km) (!n, !h) =
  let kvs = sortBy (comparing (Key.toText . fst)) (KM.toList km)
  in foldl'Step (n + 1) (fnvStep h (fromIntegral (length kvs))) kvs
  where
    foldl'Step !accN !accH [] = (accN, accH)
    foldl'Step !accN !accH ((k, v) : rest) =
      let !h1 = fnvText accH (Key.toText k)
          (!n2, !h2) = walkVal v (accN, h1)
      in foldl'Step n2 h2 rest

transformVal :: Value -> Value
transformVal Null = Null
transformVal (Bool b) = Bool (not b)
transformVal (Number s) = Number (scaleSci s)
  where
    scaleSci :: Scientific -> Scientific
    scaleSci sc = scientific (coefficient sc + 1) (base10Exponent sc)
transformVal (String t) = String (if T.length t > 32 then T.take 32 t else t)
transformVal (Array v) = Array (V.map transformVal v)
transformVal (Object km) =
  Object (KM.fromList [(k, transformVal v) | (k, v) <- KM.toList km, v /= Null])

encodeDet :: Value -> E.Encoding
encodeDet Null = E.null_
encodeDet (Bool b) = E.bool b
encodeDet (Number s) = E.scientific s
encodeDet (String t) = E.text t
encodeDet (Array v) = E.list encodeDet (V.toList v)
encodeDet (Object km) =
  let kvs = sortBy (comparing (Key.toText . fst)) (KM.toList km)
  in E.pairs (foldMap (\\(k, v) -> E.pair k (encodeDet v)) kvs)

runDecode :: Int -> BS.ByteString -> Either String (Int, Word64)
runDecode iters bs = go iters 0 14695981039346656037
  where
    go 0 !nodes !h = Right (nodes, h)
    go !k !nodes !h = case eitherDecodeStrict' bs of
      Left err -> Left err
      Right val ->
        let (!n1, !h1) = walkVal val (0, 14695981039346656037)
        in go (k - 1) (nodes + n1) (fnvStep h h1)

runRoundtrip :: Int -> BS.ByteString -> Either String (Int, Word64)
runRoundtrip iters bs = go iters 0 14695981039346656037
  where
    go 0 !bytes !h = Right (bytes, h)
    go !k !bytes !h = case eitherDecodeStrict' bs of
      Left err -> Left err
      Right val ->
        let !out = E.encodingToLazyByteString (encodeDet (transformVal val))
            (!n1, !h1) = fnvLBS 14695981039346656037 out
        in go (k - 1) (bytes + n1) (fnvStep h h1)

main :: IO ()
main = do
  args <- getArgs
  (mode, itersStr, path) <- case args of
    [m, n, p] | m == "decode" || m == "roundtrip" -> pure (m, n, p)
    _ -> die "usage: aeson-bench (decode|roundtrip) <iters> <json-file>"
  iters <- case reads itersStr of
    [(n, "")] | n > 0 -> pure n
    _ -> die ("invalid iteration count: " ++ itersStr)
  bs <- BS.readFile path
  case mode of
    "decode" -> case runDecode iters bs of
      Left err -> die err
      Right (nodes, h) ->
        putStrLn $ "bytes=" ++ show (BS.length bs) ++ " nodes=" ++ show nodes ++ " hash=" ++ showHex h ""
    _ -> case runRoundtrip iters bs of
      Left err -> die err
      Right (outBytes, h) ->
        putStrLn $ "in_bytes=" ++ show (BS.length bs) ++ " out_bytes=" ++ show outBytes ++ " hash=" ++ showHex h ""
"""

NATIVEJSON_SHA = "478d5727c2a4048e835a29c65adecc7d795360d5"

PROGRAMS = {
    "shellcheck": {
        "package": "ShellCheck-0.11.0",
        "pkg_name": "ShellCheck",
        "target": "exe:shellcheck",
        "exe": "shellcheck",
        "inputs": {
            "neofetch": (
                "https://raw.githubusercontent.com/dylanaraps/neofetch/7.1.0/neofetch",
                "3dc33493e54029fb",
            ),
            "nvm.sh": (
                "https://raw.githubusercontent.com/nvm-sh/nvm/v0.40.1/nvm.sh",
                "dc84afb1ded75ccc",
            ),
        },
        # Every check, as text and as JSON (two different printers over the same analysis).
        "runs": [
            ["-x", "-a", "-o", "all", "-f", "tty", "{input}"],
            ["-x", "-a", "-o", "all", "-f", "json1", "{input}"],
        ],
    },
    "pandoc": {
        "package": "pandoc-cli-3.9",
        "pkg_name": "pandoc-cli",
        "target": "exe:pandoc",
        "exe": "pandoc",
        "expect_zero_exit": True,
        "constraints": [
            "pandoc -http -embed_data_files",
            "pandoc-cli -lua -server -repl",
        ],
        "inputs": {
            "MANUAL.txt": (
                "https://raw.githubusercontent.com/jgm/pandoc/3.9/MANUAL.txt",
                "3aafeb8ad2064ea3",
            ),
        },
        # Four different writers over the same Markdown parse.
        "runs": [
            ["-f", "markdown", "-t", "html5", "{input}"],
            ["-f", "markdown", "-t", "latex", "{input}"],
            ["-f", "markdown", "-t", "rst", "{input}"],
            ["-f", "markdown", "-t", "json", "{input}"],
        ],
    },
    "ghc": {
        "package": "ghc-parse-bench-0.1.0.0",
        "pkg_name": "ghc-parse-bench",
        "target": "exe:ghc-parse-bench",
        "exe": "ghc-parse-bench",
        "expect_zero_exit": True,
        "files": {
            "ghc-parse-bench.cabal": GHC_PARSE_BENCH_CABAL,
            "Main.hs": GHC_PARSE_BENCH_MAIN,
        },
        # Five large, zero-CPP Haskell compiler modules from GHC 9.12.2 (~984 KB total).
        "inputs": {
            "GHC.Tc.Errors.Ppr.hs": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Tc/Errors/Ppr.hs",
                "1b13080b182df652",
            ),
            "GHC.Tc.Errors.Types.hs": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Tc/Errors/Types.hs",
                "37f63e8ccb389d1b",
            ),
            "GHC.Core.Lint.hs": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Core/Lint.hs",
                "2c58a71362a1ebf6",
            ),
            "GHC.Parser.PostProcess.hs": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Parser/PostProcess.hs",
                "e430c7c7bc58faa6",
            ),
            "GHC.Core.Opt.ConstantFold.hs": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Core/Opt/ConstantFold.hs",
                "5344a98f0260f922",
            ),
        },
        # Parse-only (lex + Happy parse + AST) and parse + SDoc pretty-print with 64-bit hash.
        "runs": [
            ["parse", "5", "{inputs}"],
            ["ppr", "2", "{inputs}"],
        ],
    },
    "ghc-compiler": {
        "package": "ghc-compile-bench-0.1.0.0",
        "pkg_name": "ghc-compile-bench",
        "target": "exe:ghc-compile-bench",
        "exe": "ghc-compile-bench",
        "expect_zero_exit": True,
        # GHC 9.12.2 bundles semaphore-compat-1.0.0; ghc-lib leaves the bound open so Hackage
        # otherwise resolves 2.0.x whose API breaks GHC.Driver.MakeSem.
        "constraints": ["semaphore-compat == 1.0.0"],
        "files": {
            "ghc-compile-bench.cabal": GHC_COMPILE_BENCH_CABAL,
            "Main.hs": GHC_COMPILE_BENCH_MAIN,
        },
        # Compiles all repo-local bench/progs/*.hs through the full 821-module GHC 9.12.2 compiler.
        "local_glob": "bench/progs/*.hs",
        "inputs": {},
        "runs": [
            ["core", "{ghc_libdir}", "2", "{inputs}"],
            ["asm", "{ghc_libdir}", "2", "{inputs}"],
        ],
    },
    "happy": {
        "package": "happy-2.1.7",
        "pkg_name": "happy",
        "target": "exe:happy",
        "exe": "happy",
        "expect_zero_exit": True,
        "find_datadir": ("happy_lib_datadir", "HappyTemplate.hs"),
        "inputs": {
            "GHC.Parser.y": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Parser.y",
                "c73af438c918759a",
            ),
        },
        "runs": [
            ["-g", "-a", "-c", "-o", "-", "{input}"],
            ["-g", "-c", "-o", "-", "{input}"],
        ],
    },
    "alex": {
        "package": "alex-3.5.4.2",
        "pkg_name": "alex",
        "target": "exe:alex",
        "exe": "alex",
        "expect_zero_exit": True,
        "inputs": {
            "GHC.Parser.Lexer.x": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Parser/Lexer.x",
                "271d3b76bece51b1",
            ),
        },
        "runs": [
            ["-g", "--template={pkg_dir}/data", "-o", "{out}", "{input}"],
            ["--template={pkg_dir}/data", "-o", "{out}", "{input}"],
        ],
    },
    "aeson": {
        "package": "aeson-bench-0.1.0.0",
        "pkg_name": "aeson-bench",
        "target": "exe:aeson-bench",
        "exe": "aeson-bench",
        "expect_zero_exit": True,
        "files": {
            "aeson-bench.cabal": AESON_BENCH_CABAL,
            "Main.hs": AESON_BENCH_MAIN,
        },
        "inputs": {
            "canada.json": (
                f"https://raw.githubusercontent.com/miloyip/nativejson-benchmark/{NATIVEJSON_SHA}/data/canada.json",
                "f83b3b354030d5dd",
            ),
            "citm_catalog.json": (
                f"https://raw.githubusercontent.com/miloyip/nativejson-benchmark/{NATIVEJSON_SHA}/data/citm_catalog.json",
                "a73e7a883f6ea8de",
            ),
            "twitter.json": (
                f"https://raw.githubusercontent.com/miloyip/nativejson-benchmark/{NATIVEJSON_SHA}/data/twitter.json",
                "a08b769f32b95f42",
            ),
        },
        "runs": [
            ["decode", "4", "{input}"],
            ["roundtrip", "2", "{input}"],
        ],
    },
}


def log(msg):
    print(msg, flush=True)


def write_if_changed(path, content):
    if os.path.exists(path):
        with open(path, "r") as f:
            if f.read() == content:
                return
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as f:
        f.write(content)


def fetch(url, dest, sha_prefix):
    if not os.path.exists(dest):
        log(f"fetch {url}")
        with urllib.request.urlopen(url, timeout=120) as r, open(dest + ".part", "wb") as f:
            shutil.copyfileobj(r, f)
        os.replace(dest + ".part", dest)
    digest = hashlib.sha256(open(dest, "rb").read()).hexdigest()
    if not digest.startswith(sha_prefix):
        sys.exit(f"{dest}: sha256 {digest} does not start with {sha_prefix}")


def ensure_cabal_index():
    """Run `cabal update` once if the Hackage index is missing (e.g. cold CI runner)."""
    cabal_home = os.environ.get("CABAL_DIR") or os.path.expanduser("~/.cabal")
    index = os.path.join(cabal_home, "packages", "hackage.haskell.org", "01-index.tar")
    if not os.path.exists(index):
        log("cabal index missing; running `cabal update`")
        subprocess.run(["cabal", "update"], check=True)


def locate_datadir(store, pkg_dir, sentinel_file):
    """Locate a Cabal package data directory containing `sentinel_file`."""
    for base in (store, pkg_dir):
        matches = glob.glob(os.path.join(base, "**", sentinel_file), recursive=True)
        if matches:
            return os.path.dirname(matches[0])
    return None


def build(name, spec, compiler, work, opt, hsc, timeout, church=None):
    """Builds the program with `compiler` ("ghc" or "hsc"); answers build metadata dict."""
    src = os.path.join(work, name, compiler)
    store = os.path.join(work, "store-" + compiler)
    pkg_dir = os.path.join(src, spec["package"])
    if spec.get("files"):
        os.makedirs(pkg_dir, exist_ok=True)
        for rel, content in spec["files"].items():
            write_if_changed(os.path.join(pkg_dir, rel), content)
    elif not os.path.isdir(pkg_dir):
        ensure_cabal_index()
        os.makedirs(src, exist_ok=True)
        subprocess.run(["cabal", "get", spec["package"], "-d", src], check=True)

    project_lines = ["packages: ."]
    if compiler == "hsc":
        project_lines.append("allow-newer: base, ghc-prim")
    if spec.get("constraints"):
        project_lines.append("constraints: " + ",\n             ".join(spec["constraints"]))
    # Enable GHC per-pass timings on the local target package only (never invalidating store deps).
    if compiler == "ghc" and spec.get("pkg_name"):
        project_lines.append(f"package {spec['pkg_name']}\n  ghc-options: -ddump-timings")
    write_if_changed(os.path.join(pkg_dir, "cabal.project"), "\n".join(project_lines) + "\n")

    # Drop the target executable build dir for BOTH compilers so cached runs compare rebuilding
    # the target executable (reusing cached store dependencies) rather than a 0s no-op for GHC.
    for d in glob.glob(os.path.join(pkg_dir, "dist-newstyle", "build", "*", "*", spec["package"], "x", spec["exe"])):
        shutil.rmtree(d)

    env = dict(os.environ)
    for k in ("HSC_TIME", "HSC_TIME_TC", "HSC_PROGRESS", "HSC_DEBUG_CACHE"):
        env.pop(k, None)
    use_church = compiler == "hsc" and bool(church)
    if compiler == "hsc":
        if use_church:
            with_compiler = hsc
        else:
            shims = os.path.join(work, "shims")
            subprocess.run([hsc, "--install-ghc-shims", shims], check=True)
            with_compiler = os.path.join(shims, "ghc")
        env["HSC_NATIVE"] = "1"
    else:
        with_compiler = shutil.which("ghc") or "ghc"

    ensure_cabal_index()
    build_env = dict(env)
    if compiler == "hsc":
        build_env["HSC_TIME"] = "1"

    if use_church:
        cmd = [
            church,
            f"--store-dir={store}",
            "--reuse-cabal-packages=true",
            "--hsc-backend=native",
            "-v2",
            "build",
            spec["target"],
            "-j2",
            "-w",
            with_compiler,
            f"--ghc-options=-O{opt}",
            f"--enable-optimization={min(opt, 2)}",
        ]
    else:
        cmd = [
            "cabal", f"--store-dir={store}", "build", spec["target"], "-j2", "-w", with_compiler,
            f"--ghc-options=-O{opt}", f"--enable-optimization={min(opt, 2)}",
        ]
    log(f"build {name} with {compiler}: {' '.join(cmd)}")
    logf = os.path.join(work, f"{name}-{compiler}-build.log")
    t = time.monotonic()
    with open(logf, "w") as lf:
        r = subprocess.run(cmd, cwd=pkg_dir, env=build_env, stdout=lf, stderr=subprocess.STDOUT, timeout=timeout)
    secs = time.monotonic() - t
    if r.returncode != 0:
        subprocess.run(["tail", "-40", logf])
        sys.exit(f"{name}: the {compiler} build failed (log {logf})")

    # Never set HSC_TIME=1 or -v2 on `list-bin`.
    if use_church:
        list_bin_cmd = [
            church,
            f"--store-dir={store}",
            "--reuse-cabal-packages=true",
            "--hsc-backend=native",
            "list-bin",
            spec["target"],
            "-w",
            with_compiler,
            f"--enable-optimization={min(opt, 2)}",
        ]
    else:
        list_bin_cmd = [
            "cabal", f"--store-dir={store}", "list-bin", spec["target"], "-w", with_compiler,
            f"--enable-optimization={min(opt, 2)}",
        ]
    exe = subprocess.run(
        list_bin_cmd,
        cwd=pkg_dir, env=env, capture_output=True, text=True, check=True,
    ).stdout.strip().splitlines()[-1]

    log_text = Path(logf).read_text(errors="replace")
    if compiler == "hsc":
        parsed = timing_parse.parse_hsc_time(log_text)
        # Prefer final whole-program link/optimise invocation for per-phase buckets and
        # native-cache stats when present, while also keeping summed totals across all invocations.
        final_phases = parsed["last_phases_ms"] or parsed["phases_ms"]
        final_native_cache = (
            parsed["last_native_cache"] if parsed["invocations"] > 0 else parsed["native_cache"]
        )
        timing_info = {
            "invocations": parsed["invocations"],
            "phases_ms": parsed["phases_ms"],
            "final_phases_ms": final_phases,
            "final_total_ms": final_phases.get("total", 0.0),
            "native_cache": parsed["native_cache"],
            "final_native_cache": final_native_cache,
            "buckets_ms": timing_parse.bucket_hsc(final_phases),
        }
    else:
        parsed = timing_parse.parse_ghc_timings(log_text)
        timing_info = {
            "phases_ms": parsed["phases_ms"],
            "alloc_bytes": parsed["alloc_bytes"],
            "total_cpu_ms": parsed["total_cpu_ms"],
            "total_alloc_bytes": parsed["total_alloc_bytes"],
            "module_count": parsed["module_count"],
            "buckets_ms": timing_parse.bucket_ghc(parsed["phases_ms"], wall_ms=secs * 1000.0),
        }

    run_env = dict(os.environ)
    if spec.get("find_datadir"):
        var_name, sentinel = spec["find_datadir"]
        found_dir = locate_datadir(store, pkg_dir, sentinel)
        if found_dir:
            run_env[var_name] = found_dir

    return {
        "exe": exe,
        "seconds": secs,
        "pkg_dir": pkg_dir,
        "store": store,
        "run_env": run_env,
        "timing": timing_info,
    }


def run_once(exe, args, env=None):
    uses_out = "{out}" in args
    out_path = None
    actual_args = list(args)
    if uses_out:
        fd, out_path = tempfile.mkstemp(prefix="realworld-out-")
        os.close(fd)
        actual_args = [out_path if a == "{out}" else a for a in actual_args]
    try:
        t = time.perf_counter()
        p = subprocess.run([exe] + actual_args, env=env, capture_output=True)
        elapsed = time.perf_counter() - t
        stdout = p.stdout
        if uses_out and os.path.exists(out_path):
            stdout = stdout + Path(out_path).read_bytes()
        return elapsed, (p.returncode, stdout, p.stderr)
    finally:
        if out_path and os.path.exists(out_path):
            os.unlink(out_path)


def expand_cases(inputs, runs, extra_vars=None):
    """Yields (case_label, out_stem, argv) for a program's inputs and run templates."""
    extra_vars = extra_vars or {}

    def subst(tok, path=None):
        s = tok
        if path is not None:
            s = s.replace("{input}", path)
        for k, v in extra_vars.items():
            s = s.replace("{" + k + "}", v)
        return s

    def label_tok(tok):
        if tok in ("{input}", "{inputs}"):
            return None
        if "{pkg_dir}" in tok or "{ghc_libdir}" in tok or tok == "{out}":
            return None
        return tok

    batch_runs = [(k, argv) for k, argv in enumerate(runs) if "{inputs}" in argv]
    per_input_runs = [(k, argv) for k, argv in enumerate(runs) if "{inputs}" not in argv]
    for iname, path in inputs.items():
        for k, argv in per_input_runs:
            args = [subst(x, path) for x in argv]
            lbl = [t for t in (label_tok(x) for x in argv) if t]
            case = f"{iname} {' '.join(lbl)}".strip()
            yield case, f"{iname}-{k}", args
    if batch_runs:
        all_paths = list(inputs.values())
        for k, argv in batch_runs:
            args = []
            label_parts = []
            for x in argv:
                if x == "{inputs}":
                    args.extend(all_paths)
                else:
                    args.append(subst(x))
                    lt = label_tok(x)
                    if lt:
                        label_parts.append(lt)
            case = f"{len(all_paths)} files {' '.join(label_parts)}".strip()
            yield case, f"all-{k}", args


def format_duration(seconds):
    """Format a duration in seconds, adding (Xm Ys) when >= 60s for quick scanning."""
    if seconds < 60.0:
        return f"{seconds:.1f}s"
    total_secs = int(round(seconds))
    mins, rem = divmod(total_secs, 60)
    if mins >= 60:
        hrs, mins = divmod(mins, 60)
        return f"{seconds:.1f}s ({hrs}h {mins}m {rem}s)"
    return f"{seconds:.1f}s ({mins}m {rem}s)"


def format_ratio_vs_ghc(ratio, bold_ratio=True):
    """Format an hsc/GHC time ratio (lower is faster) with explicit speedup/slowdown wording."""
    if ratio is None or ratio <= 0:
        return "-"
    r_str = f"**{ratio:.2f}x**" if bold_ratio else f"{ratio:.2f}x"
    if abs(ratio - 1.0) < 0.005:
        return f"{r_str} (parity)"
    if ratio < 1.0:
        return f"{r_str} ({1.0 / ratio:.2f}x faster)"
    return f"{r_str} ({ratio:.2f}x slower)"


def describe_case(program, case_label):
    """Return `(short_case, workload_description)` for a program's raw `expand_cases` label."""
    if program == "ghc-compiler":
        m = re.match(r"^(\d+)\s+files\s+(core|asm)\s+(\d+)$", case_label)
        if m:
            n_files, mode, iters = m.groups()
            if mode == "core":
                return (
                    "core",
                    f"Compile {n_files} `bench/progs/*.hs` → Core `-O1` (×{iters} iters)",
                )
            return (
                "asm",
                f"Compile {n_files} `bench/progs/*.hs` → x86_64 NCG asm `-O1` (×{iters} iters)",
            )
    elif program == "ghc":
        m = re.match(r"^(\d+)\s+files\s+(parse|ppr)\s+(\d+)$", case_label)
        if m:
            n_files, mode, iters = m.groups()
            if mode == "parse":
                return ("parse", f"Parse {n_files} GHC 9.12.2 modules (×{iters} iters)")
            return (
                "ppr",
                f"Parse + SDoc pretty-print {n_files} GHC 9.12.2 modules (×{iters} iters)",
            )
    elif program == "happy":
        m = re.match(r"^(\S+)\s+(.*)$", case_label)
        if m:
            inp, flags = m.groups()
            flag_toks = flags.split()
            compact = " ".join(t for t in flag_toks if t not in ("-o", "-")) or flags
            if "-a" in flag_toks:
                return (compact, f"`{inp}` — LALR(1) tables (`{compact}`, array+coercions)")
            return (compact, f"`{inp}` — LALR(1) tables (`{compact}`)")
    elif program == "alex":
        m = re.match(r"^(\S+)\s*(.*)$", case_label)
        if m:
            inp, flags = m.groups()
            if "-g" in flags.split():
                return ("-g", f"`{inp}` — DFA lexer tables (`-g`, GHC extensions)")
            return ("h98", f"`{inp}` — DFA lexer tables (Haskell 98)")
    elif program == "aeson":
        m = re.match(r"^(\S+)\s+(decode|roundtrip)\s+(\d+)$", case_label)
        if m:
            inp, mode, iters = m.groups()
            if mode == "decode":
                return (
                    f"{inp} decode",
                    f"`{inp}` — strict JSON decode + AST walk (×{iters} iters)",
                )
            return (
                f"{inp} roundtrip",
                f"`{inp}` — decode + transform + Builder encode (×{iters} iters)",
            )
    elif program == "shellcheck":
        m = re.match(r"^(\S+)\s+.*-f\s+(\S+)$", case_label)
        if m:
            inp, fmt = m.groups()
            return (f"{inp} ({fmt})", f"`{inp}` — lint all checks (`-f {fmt}`)")
    elif program == "pandoc":
        m = re.match(r"^(\S+)\s+-f\s+(\S+)\s+-t\s+(\S+)$", case_label)
        if m:
            inp, src_fmt, dst_fmt = m.groups()
            return (f"{src_fmt}->{dst_fmt}", f"`{inp}` — {src_fmt} → {dst_fmt}")
    return (case_label, f"`{case_label}`")


def short_chart_label(program, case_label, multi_program):
    """Build a concise, Mermaid-safe x-axis label for `xychart-beta`."""
    short_case, _ = describe_case(program, case_label)
    if program == "ghc-compiler":
        label = f"ghc-compiler: {short_case}" if multi_program else f"Runtime: {short_case}"
    elif program == "aeson":
        m = re.match(r"^(\S+)\s+(decode|roundtrip)\s+\d+$", case_label)
        if m:
            stem = Path(m.group(1)).stem.split("_")[0]
            mode_abbr = "dec" if m.group(2) == "decode" else "rt"
            label = f"aeson: {stem} {mode_abbr}" if multi_program else f"{stem} {mode_abbr}"
        else:
            label = f"{program}: {short_case}" if multi_program else short_case
    elif multi_program:
        label = f"{program}: {short_case}"
    else:
        label = short_case
    return label.replace('"', "'").replace("[", "(").replace("]", ")")


def case_status(program, case_data):
    """Return `(ok, markdown_label)` for a case's output parity and exit status."""
    same = bool(case_data.get("same_output"))
    expect_zero = bool(PROGRAMS.get(program, {}).get("expect_zero_exit"))
    exit_code = case_data.get("exit_code", 0)
    bad_exit = False
    if expect_zero:
        if isinstance(exit_code, list):
            bad_exit = any(c != 0 for c in exit_code)
        else:
            bad_exit = exit_code != 0
    if same and not bad_exit:
        return (True, "✅ exact hash match" if program == "ghc-compiler" else "✅ exact match")
    if bad_exit:
        return (False, "❌ **exit!=0**")
    return (False, "❌ **differs**")


def _ghc_timings_note(program, bt_g):
    """Return `(heading, note)` clarifying the scope of GHC `-ddump-timings`."""
    spec = PROGRAMS.get(program, {})
    pkg_name = spec.get("pkg_name") or program
    mod_count = bt_g.get("module_count")
    mod_suffix = f", {mod_count} module{'s' if mod_count != 1 else ''}" if mod_count else ""
    if program == "ghc-compiler":
        heading = f"**GHC local target driver passes only (`{pkg_name}`{mod_suffix}, `-ddump-timings`)**"
        note = (
            f"> **Note:** `-ddump-timings` only instruments the local target driver package (`{pkg_name}`) "
            "so cached store dependencies are never invalidated. `GHC build (s)` above measures full "
            "`cabal build` wall time, including building `ghc-lib` (821 modules) whenever it is not cached "
            "in the store — so `Total GHC CPU` below reflects only the small driver package, not `ghc-lib`."
        )
        return heading, note

    dep_hint = {
        "ghc": " (such as `ghc-lib-parser`)",
        "aeson": " (such as `aeson`)",
    }.get(program, "")
    heading = f"**GHC local target package top passes (`{pkg_name}`{mod_suffix}, `-ddump-timings`)**"
    note = (
        f"> **Note:** `-ddump-timings` only instruments the local target package (`{pkg_name}`) so store "
        "dependencies stay cacheable. `GHC build (s)` above measures full `cabal build` wall time, "
        f"including any uncached store dependencies{dep_hint} — so `Total GHC CPU` below covers only "
        f"`{pkg_name}`, not store dependencies."
    )
    return heading, note


def _render_xychart(title, labels, values):
    """Render a Mermaid `xychart-beta` bar chart with a 1.0x GHC parity reference line."""
    if len(labels) < 2 or len(labels) != len(values):
        return []
    y_max = max(max(values + [1.0]) * 1.15, 1.2)
    safe_title = title.replace('"', "'")
    return [
        "",
        "```mermaid",
        "xychart-beta",
        f'    title "{safe_title}"',
        "    x-axis [" + ", ".join(f'"{lbl}"' for lbl in labels) + "]",
        f'    y-axis "hsc / GHC ratio" 0 --> {y_max:.2f}',
        "    bar [" + ", ".join(f"{v:.2f}" for v in values) + "]",
        "    line [" + ", ".join("1.0" for _ in values) + "]",
        "```",
    ]


def _geomean(values):
    pos = [v for v in values if v is not None and v > 0]
    return statistics.geometric_mean(pos) if pos else None


def render_report(results):
    """Render the Markdown summary (`report.md` / `$GITHUB_STEP_SUMMARY`) from `times.json` data."""
    opt = results.get("opt", 1)
    hsc_builder = results.get("hsc_builder") or "cabal"
    programs = results.get("programs") or {}
    prog_names = list(programs.keys())
    is_ghc_compiler_only = prog_names == ["ghc-compiler"]
    multi_program = len(prog_names) > 1

    # Collect per-case runtime rows across all programs.
    runtime_rows = []
    for name, prog in programs.items():
        for case, cdata in (prog.get("cases") or {}).items():
            g_min = float(cdata.get("ghc_min_ms", 0.0))
            h_min = float(cdata.get("hsc_min_ms", 0.0))
            g_med = float(cdata.get("ghc_median_ms", 0.0))
            h_med = float(cdata.get("hsc_median_ms", 0.0))
            r_min = (h_min / g_min) if g_min > 0 else None
            r_med = (h_med / g_med) if g_med > 0 else None
            ok, parity_cell = case_status(name, cdata)
            short_case, workload = describe_case(name, case)
            runtime_rows.append({
                "program": name,
                "case": case,
                "short_case": short_case,
                "workload": workload,
                "g_min": g_min,
                "h_min": h_min,
                "r_min": r_min,
                "g_med": g_med,
                "h_med": h_med,
                "r_med": r_med,
                "ok": ok,
                "parity_cell": parity_cell,
            })

    total_cases = len(runtime_rows)
    ok_cases = sum(1 for r in runtime_rows if r["ok"])
    geo_min = _geomean([r["r_min"] for r in runtime_rows])
    geo_med = _geomean([r["r_med"] for r in runtime_rows])

    lines = []

    # ── Top-level At-a-Glance Summary ─────────────────────────────────────────
    if is_ghc_compiler_only:
        gc_prog = programs["ghc-compiler"]
        b = gc_prog.get("build_seconds") or {"ghc": 0.0, "hsc": 0.0}
        bt_h = (gc_prog.get("build_timing") or {}).get("hsc") or {}
        ghc_s, hsc_s = float(b.get("ghc", 0.0)), float(b.get("hsc", 0.0))
        build_ratio = (hsc_s / ghc_s) if ghc_s > 0 else None
        link_s = float(bt_h.get("final_total_ms", 0.0)) / 1000.0

        case_snippets = []
        for r in runtime_rows:
            lbl = "Core `-O1`" if r["short_case"] == "core" else (
                "x86_64 NCG asm" if r["short_case"] == "asm" else f"`{r['short_case']}`"
            )
            val = f"**{r['r_med']:.2f}x**" if r["r_med"] is not None else "-"
            case_snippets.append(f"{lbl}: {val}")
        parity_badge = (
            f"✅ {ok_cases}/{total_cases} exact hash match"
            if ok_cases == total_cases and total_cases > 0
            else f"❌ {ok_cases}/{total_cases} exact"
        )
        rt_details = " · ".join(case_snippets + [f"Parity: {parity_badge}"])
        if geo_med is not None:
            if abs(geo_med - 1.0) < 0.005:
                rt_plain = "`hsc`-built GHC runs at parity with GHC-built GHC"
            elif geo_med < 1.0:
                rt_plain = f"`hsc`-built GHC is **{1.0 / geo_med:.2f}x faster** than GHC-built GHC"
            else:
                rt_plain = f"`hsc`-built GHC takes **{geo_med:.2f}x** as long as GHC-built GHC"
            rt_details = f"{rt_plain} ({rt_details})"
        build_details = (
            f"`hsc`: **{format_duration(hsc_s)}** (`hsc link`: {link_s:.1f}s) "
            f"vs GHC: **{format_duration(ghc_s)}**"
        )

        lines += [
            f"## Full GHC 9.12.2 Compiler Benchmark (`hsc`-compiled GHC vs GHC-compiled GHC, -O{opt})",
            "",
            f"> **At a Glance** — Full 821-module GHC 9.12.2 (`ghc-lib == 9.12.2.20250421`), `hsc` built via `{hsc_builder}`",
            "",
            "| Metric | What It Measures | hsc / GHC | Details |",
            "|---|---|---|---|",
            f"| **1. Runtime Speed** | `hsc`-compiled GHC vs GHC-compiled GHC running on `bench/progs/*.hs` | {format_ratio_vs_ghc(geo_med)} | {rt_details} |",
            f"| **2. Build Time** | `hsc` vs GHC compiling GHC (`ghc-lib`, 821 modules) | {format_ratio_vs_ghc(build_ratio)} | {build_details} |",
        ]
    else:
        prog_list = ", ".join(f"`{p}`" for p in prog_names) if prog_names else "(none)"
        total_ghc_s = sum(float((p.get("build_seconds") or {}).get("ghc", 0.0)) for p in programs.values())
        total_hsc_s = sum(float((p.get("build_seconds") or {}).get("hsc", 0.0)) for p in programs.values())
        total_build_ratio = (total_hsc_s / total_ghc_s) if total_ghc_s > 0 else None
        parity_badge = (
            f"✅ {ok_cases}/{total_cases} exact match"
            if ok_cases == total_cases and total_cases > 0
            else f"❌ {ok_cases}/{total_cases} exact"
        )
        prog_word = "program" if len(prog_names) == 1 else "programs"
        case_word = "case" if total_cases == 1 else "cases"

        lines += [
            f"## Real-World Programs Benchmark (`hsc` vs GHC, -O{opt})",
            "",
            f"> **At a Glance** — Programs: {prog_list} · `hsc` built via `{hsc_builder}`",
            "",
            "| Metric | hsc / GHC | Details |",
            "|---|---|---|",
            f"| **1. Runtime Speed** (geomean median) | {format_ratio_vs_ghc(geo_med)} | {total_cases} {case_word} across {len(prog_names)} {prog_word} · Parity: {parity_badge} |",
            f"| **2. Build Time** (total wall) | {format_ratio_vs_ghc(total_build_ratio)} | `hsc`: **{format_duration(total_hsc_s)}** vs GHC: **{format_duration(total_ghc_s)}** |",
        ]
        if "ghc-compiler" in programs:
            gc_rows = [r for r in runtime_rows if r["program"] == "ghc-compiler"]
            gc_geo_med = _geomean([r["r_med"] for r in gc_rows])
            gc_b = programs["ghc-compiler"].get("build_seconds") or {"ghc": 0.0, "hsc": 0.0}
            gc_ghc_s, gc_hsc_s = float(gc_b.get("ghc", 0.0)), float(gc_b.get("hsc", 0.0))
            gc_build_ratio = (gc_hsc_s / gc_ghc_s) if gc_ghc_s > 0 else None
            lines.append(
                f"| **GHC Compiler (`ghc-compiler`)** | Runtime: {format_ratio_vs_ghc(gc_geo_med)} · Build: {format_ratio_vs_ghc(gc_build_ratio)} | "
                f"`hsc`-compiled GHC runtime vs GHC-compiled GHC; `ghc-lib` build: **{format_duration(gc_hsc_s)}** vs **{format_duration(gc_ghc_s)}** |"
            )

    # ── Section 1: Runtime Speed ──────────────────────────────────────────────
    lines.append("")
    if is_ghc_compiler_only:
        lines += [
            f"### 1. Runtime Speed: `hsc`-compiled GHC vs GHC-compiled GHC (-O{opt})",
            "",
            "Both binaries are GHC 9.12.2 (`ghc-lib`) executing the compiler pipeline on `bench/progs/*.hs`. "
            "Lower is faster (`< 1.00x` means `hsc`-compiled GHC runs faster than GHC-compiled GHC).",
            "",
            "| Case | Workload | GHC-built med (ms) | hsc-built med (ms) | Speed vs GHC (med) | GHC-built min (ms) | hsc-built min (ms) | min hsc/GHC | Output Parity |",
            "|---|---|---:|---:|---|---:|---:|---:|---|",
        ]
        for r in runtime_rows:
            min_ratio_str = f"{r['r_min']:.3f}x" if r["r_min"] is not None else "-"
            lines.append(
                f"| `{r['short_case']}` | {r['workload']} | {r['g_med']:.1f} | {r['h_med']:.1f} | "
                f"{format_ratio_vs_ghc(r['r_med'])} | {r['g_min']:.1f} | {r['h_min']:.1f} | "
                f"{min_ratio_str} | {r['parity_cell']} |"
            )
        if runtime_rows:
            geo_min_str = f"**{geo_min:.3f}x**" if geo_min is not None else "-"
            parity_tot = f"✅ {ok_cases}/{total_cases} exact" if ok_cases == total_cases else f"❌ {ok_cases}/{total_cases} exact"
            lines.append(
                f"| **geomean** | | | | {format_ratio_vs_ghc(geo_med)} | | | {geo_min_str} | {parity_tot} |"
            )

        chart_labels = [short_chart_label("ghc-compiler", r["case"], False) for r in runtime_rows if r["r_med"] is not None]
        chart_values = [r["r_med"] for r in runtime_rows if r["r_med"] is not None]
        gc_b = programs["ghc-compiler"].get("build_seconds") or {"ghc": 0.0, "hsc": 0.0}
        if float(gc_b.get("ghc", 0.0)) > 0:
            chart_labels.append("Build: ghc-lib")
            chart_values.append(float(gc_b.get("hsc", 0.0)) / float(gc_b["ghc"]))
        lines += _render_xychart(
            f"GHC 9.12.2 (-O{opt}): hsc / GHC ratio (lower is faster, line = 1.0x parity)",
            chart_labels,
            chart_values,
        )
    else:
        lines += [
            f"### 1. Runtime Speed (`hsc`-compiled vs GHC-compiled binaries, -O{opt})",
            "",
            "Lower is faster (`< 1.00x` means the `hsc`-compiled binary runs faster than the GHC-compiled binary).",
            "",
            "| Program | Workload | GHC med (ms) | hsc med (ms) | Speed vs GHC (med) | GHC min (ms) | hsc min (ms) | min hsc/GHC | Output Parity |",
            "|---|---|---:|---:|---|---:|---:|---:|---|",
        ]
        for r in runtime_rows:
            min_ratio_str = f"{r['r_min']:.3f}x" if r["r_min"] is not None else "-"
            lines.append(
                f"| {r['program']} | {r['workload']} | {r['g_med']:.1f} | {r['h_med']:.1f} | "
                f"{format_ratio_vs_ghc(r['r_med'])} | {r['g_min']:.1f} | {r['h_min']:.1f} | "
                f"{min_ratio_str} | {r['parity_cell']} |"
            )
        if runtime_rows:
            geo_min_str = f"**{geo_min:.3f}x**" if geo_min is not None else "-"
            parity_tot = f"✅ {ok_cases}/{total_cases} exact" if ok_cases == total_cases else f"❌ {ok_cases}/{total_cases} exact"
            lines.append(
                f"| **geomean** | | | | {format_ratio_vs_ghc(geo_med)} | | | {geo_min_str} | {parity_tot} |"
            )

        chart_labels = [
            short_chart_label(r["program"], r["case"], multi_program)
            for r in runtime_rows if r["r_med"] is not None
        ]
        chart_values = [r["r_med"] for r in runtime_rows if r["r_med"] is not None]
        lines += _render_xychart(
            f"Runtime speed (-O{opt}): hsc / GHC median ratio (lower is faster, line = 1.0x parity)",
            chart_labels,
            chart_values,
        )

    # ── Section 2: Compile / Build Times & Phase Breakdown ───────────────────
    compile_heading = (
        f"### 2. Compiling GHC (`ghc-lib`, 821 modules) — Build Time (`hsc` vs GHC, -O{opt})"
        if is_ghc_compiler_only
        else f"### 2. Compile Times (`hsc` vs GHC, -O{opt})"
    )
    lines += [
        "",
        compile_heading,
        "",
        "Dependencies come from the store when cached; the target executable is always rebuilt for both compilers. "
        "The 4 `hsc` phase columns break down the final executable whole-program link/optimise invocation (`hsc link`).",
        "",
        "| Program | GHC build (s) | hsc build (s) | hsc / GHC | hsc link (s) | Front-end (s) | Optimise (s) | Codegen (s) | Link/Other (s) | native-cache |",
        "|---|---:|---:|---|---:|---:|---:|---:|---:|---|",
    ]
    sum_ghc_s = 0.0
    sum_hsc_s = 0.0
    sum_link_s = 0.0
    sum_buckets = {k: 0.0 for k in timing_parse.BUCKETS}
    for name, prog in programs.items():
        b = prog.get("build_seconds") or {"ghc": 0.0, "hsc": 0.0}
        bt_h = (prog.get("build_timing") or {}).get("hsc") or {}
        hb = bt_h.get("buckets_ms") or {k: 0.0 for k in timing_parse.BUCKETS}
        ghc_s = float(b.get("ghc", 0.0))
        hsc_s = float(b.get("hsc", 0.0))
        link_s = float(bt_h.get("final_total_ms", 0.0)) / 1000.0
        sum_ghc_s += ghc_s
        sum_hsc_s += hsc_s
        sum_link_s += link_s
        for k in timing_parse.BUCKETS:
            sum_buckets[k] += float(hb.get(k, 0.0)) / 1000.0
        nc = bt_h.get("final_native_cache")
        nc_str = f"{nc['hits']}/{nc['units']} hits" if nc else "-"
        ratio = (hsc_s / ghc_s) if ghc_s > 0 else None
        lines.append(
            f"| {name} | {ghc_s:.1f} | {hsc_s:.1f} | {format_ratio_vs_ghc(ratio)} | {link_s:.1f} | "
            f"{hb.get('front_end', 0.0) / 1000:.1f} | {hb.get('optimise', 0.0) / 1000:.1f} | "
            f"{hb.get('codegen', 0.0) / 1000:.1f} | {hb.get('link_other', 0.0) / 1000:.1f} | {nc_str} |"
        )
    if multi_program:
        tot_ratio = (sum_hsc_s / sum_ghc_s) if sum_ghc_s > 0 else None
        lines.append(
            f"| **total** | **{sum_ghc_s:.1f}** | **{sum_hsc_s:.1f}** | {format_ratio_vs_ghc(tot_ratio)} | "
            f"**{sum_link_s:.1f}** | **{sum_buckets['front_end']:.1f}** | **{sum_buckets['optimise']:.1f}** | "
            f"**{sum_buckets['codegen']:.1f}** | **{sum_buckets['link_other']:.1f}** | |"
        )

    # ── Detailed Collapsible Phase Tables ────────────────────────────────────
    for name, prog in programs.items():
        bt_h = (prog.get("build_timing") or {}).get("hsc") or {}
        bt_g = (prog.get("build_timing") or {}).get("ghc") or {}
        final_phases = bt_h.get("final_phases_ms") or {}
        if final_phases or bt_g.get("phases_ms"):
            lines += [
                "",
                f"<details><summary>Detailed compile phases: {name}</summary>",
                "",
            ]
            if final_phases:
                lines.append("**hsc final executable link/optimise phases (`HSC_TIME=1`)**")
                lines.append("")
                lines += timing_parse.format_hsc_phase_table(final_phases, bt_h.get("final_native_cache"))
                lines.append("")
            if bt_g.get("phases_ms"):
                ghc_heading, ghc_note = _ghc_timings_note(name, bt_g)
                lines.append(ghc_heading)
                lines.append("")
                lines.append(ghc_note)
                lines.append("")
                lines += timing_parse.format_ghc_top_passes(bt_g, top_n=10)
                lines.append("")
            lines.append("</details>")

    return "\n".join(lines) + "\n"


def parse_max_link_seconds(specs):
    """Parse repeatable `PROGRAM=SECONDS` link-time ceiling specifications."""
    limits = {}
    for spec in specs or ():
        if "=" not in spec:
            raise ValueError(f"invalid --max-link-seconds {spec!r}: expected PROGRAM=SECONDS")
        prog, raw_sec = spec.split("=", 1)
        prog = prog.strip()
        if prog not in PROGRAMS:
            raise ValueError(f"unknown program {prog!r} in --max-link-seconds (known: {', '.join(sorted(PROGRAMS))})")
        if prog in limits:
            raise ValueError(f"duplicate --max-link-seconds for {prog!r}")
        try:
            sec = float(raw_sec)
        except ValueError as exc:
            raise ValueError(f"invalid seconds {raw_sec!r} in --max-link-seconds {spec!r}") from exc
        if not math.isfinite(sec) or sec <= 0:
            raise ValueError(f"seconds must be positive in --max-link-seconds {spec!r}")
        limits[prog] = sec
    return limits


def check_link_time_regressions(results, max_link_seconds):
    """Check each configured program's final `hsc link` time (`final_total_ms`) against its ceiling."""
    if not max_link_seconds:
        return {"checked": False, "limits": {}, "entries": [], "failures": []}
    programs = results.get("programs", {})
    entries = []
    failures = []
    for name, limit_s in max_link_seconds.items():
        if name not in programs:
            continue
        prog = programs[name]
        bt_h = (prog.get("build_timing") or {}).get("hsc") or {}
        final_ms = float(bt_h.get("final_total_ms") or 0.0)
        if math.isfinite(final_ms) and final_ms > 0:
            actual_s = final_ms / 1000.0
            metric = "hsc link"
        else:
            actual_s = float((prog.get("build_seconds") or {}).get("hsc") or 0.0)
            metric = "hsc build"
        ok = actual_s <= limit_s
        entries.append({
            "program": name,
            "metric": metric,
            "actual_s": actual_s,
            "limit_s": limit_s,
            "ok": ok,
        })
        if not ok:
            failures.append(
                f"{name} ({metric}): {actual_s:.1f}s > limit {limit_s:.1f}s "
                f"(+{100.0 * (actual_s / limit_s - 1.0):.1f}% over ceiling)"
            )
    return {
        "checked": bool(entries),
        "limits": dict(max_link_seconds),
        "entries": entries,
        "failures": failures,
    }


def format_link_time_guardrails(link_check):
    if not link_check or not link_check.get("checked"):
        return ""
    lines = [
        "",
        "### Compile-Time Guardrails (`hsc link` ceiling)",
        "",
        "| Program | Metric | Observed (s) | Limit (s) | Status |",
        "|---|---|---:|---:|---|",
    ]
    for e in link_check["entries"]:
        status = "✅ PASS" if e["ok"] else "❌ FAIL"
        lines.append(
            f"| {e['program']} | {e['metric']} | {e['actual_s']:.1f} | {e['limit_s']:.1f} | {status} |"
        )
    lines.append("")
    return "\n".join(lines) + "\n"


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--hsc", required=True)
    ap.add_argument("--church", help="optional path to church binary to drive hsc builds instead of cabal")
    ap.add_argument("--work", required=True)
    ap.add_argument("--opt", type=int, default=1, help="optimisation level for both compilers")
    ap.add_argument("--runs", type=int, default=5)
    ap.add_argument("--program", action="append", choices=sorted(PROGRAMS), help="program to run; repeat for several")
    ap.add_argument("--repo-root", default=os.getcwd(), help="repository root for local_glob inputs (default: cwd)")
    ap.add_argument("--summary")
    ap.add_argument("--build-timeout", type=int, default=3 * 3600)
    ap.add_argument("--max-link-seconds", action="append", metavar="PROGRAM=SECONDS",
                    help="fail if PROGRAM's final hsc link time exceeds SECONDS; repeatable")
    a = ap.parse_args()
    try:
        max_link_seconds = parse_max_link_seconds(a.max_link_seconds)
    except ValueError as exc:
        ap.error(str(exc))
    work = os.path.abspath(a.work)
    hsc = os.path.abspath(a.hsc)
    church = os.path.abspath(a.church) if a.church else None
    repo_root = os.path.abspath(a.repo_root)
    os.makedirs(work, exist_ok=True)
    ghc_bin = shutil.which("ghc") or "ghc"
    ghc_libdir = subprocess.check_output([ghc_bin, "--print-libdir"], text=True).strip()

    results = {"opt": a.opt, "hsc_builder": "church" if church else "cabal", "programs": {}}
    failed = False
    for name in a.program or list(PROGRAMS):
        spec = PROGRAMS[name]
        inputs = {}
        for iname, (url, sha) in spec.get("inputs", {}).items():
            dest = os.path.join(work, "inputs", iname)
            os.makedirs(os.path.dirname(dest), exist_ok=True)
            fetch(url, dest, sha)
            inputs[iname] = dest
        if spec.get("local_glob"):
            local_files = sorted(glob.glob(os.path.join(repo_root, spec["local_glob"])))
            if not local_files:
                sys.exit(f"{name}: local_glob matched no files: {os.path.join(repo_root, spec['local_glob'])}")
            for p in local_files:
                inputs[os.path.basename(p)] = os.path.abspath(p)

        builds = {}
        for compiler in ("ghc", "hsc"):
            builds[compiler] = build(name, spec, compiler, work, a.opt, hsc, a.build_timeout, church=church)

        prog = {
            "build_seconds": {c: builds[c]["seconds"] for c in ("ghc", "hsc")},
            "build_timing": {c: builds[c]["timing"] for c in ("ghc", "hsc")},
            "cases": {},
        }
        cases_by_compiler = {
            c: list(expand_cases(
                inputs,
                spec["runs"],
                extra_vars={"ghc_libdir": ghc_libdir, "pkg_dir": builds[c]["pkg_dir"]},
            ))
            for c in ("ghc", "hsc")
        }
        for (case, out_stem, args_g), (_, _, args_h) in zip(cases_by_compiler["ghc"], cases_by_compiler["hsc"]):
            args_map = {"ghc": args_g, "hsc": args_h}
            # A warm-up of each, which must agree.
            _, out_g = run_once(builds["ghc"]["exe"], args_map["ghc"], env=builds["ghc"]["run_env"])
            _, out_h = run_once(builds["hsc"]["exe"], args_map["hsc"], env=builds["hsc"]["run_env"])
            same = out_g == out_h
            bad_exit = spec.get("expect_zero_exit") and (out_g[0] != 0 or out_h[0] != 0)
            if not same or bad_exit:
                failed = True
                for c, o in (("ghc", out_g), ("hsc", out_h)):
                    with open(os.path.join(work, f"{name}-{out_stem}-{c}.out"), "wb") as f:
                        f.write(o[1] + b"\n--- stderr ---\n" + o[2] + f"\n--- exit {o[0]}\n".encode())
            times = {"ghc": [], "hsc": []}
            for i in range(a.runs):
                order = ("ghc", "hsc") if i % 2 == 0 else ("hsc", "ghc")
                for c in order:
                    t, _ = run_once(builds[c]["exe"], args_map[c], env=builds[c]["run_env"])
                    times[c].append(t)
            g_min, h_min = min(times["ghc"]), min(times["hsc"])
            g_med, h_med = statistics.median(times["ghc"]), statistics.median(times["hsc"])
            prog["cases"][case] = {
                "same_output": same,
                "exit_code": out_g[0] if same else [out_g[0], out_h[0]],
                "ghc": times["ghc"],
                "hsc": times["hsc"],
                "ghc_min_ms": g_min * 1000,
                "hsc_min_ms": h_min * 1000,
                "ghc_median_ms": g_med * 1000,
                "hsc_median_ms": h_med * 1000,
            }
        results["programs"][name] = prog

    link_check = check_link_time_regressions(results, max_link_seconds)
    results["link_time_check"] = link_check

    with open(os.path.join(work, "times.json"), "w") as f:
        json.dump(results, f, indent=1)

    report = render_report(results) + format_link_time_guardrails(link_check)
    with open(os.path.join(work, "report.md"), "w") as f:
        f.write(report)
    if a.summary:
        with open(a.summary, "a") as f:
            f.write(report)
    print(report)
    if failed:
        sys.exit("outputs differ or unexpected non-zero exit between the hsc and GHC builds")
    if link_check["failures"]:
        sys.exit(
            "compile-time link guardrail exceeded:\n  - "
            + "\n  - ".join(link_check["failures"])
        )


if __name__ == "__main__":
    main()
