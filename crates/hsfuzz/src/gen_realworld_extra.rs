//! Additional real-world Haskell program generators for `hsfuzz` v3:
//! - `rw_template_haskell`: Template Haskell quotes/splices, typed TH, `reify`, `DeriveLift`
//! - `rw_exceptions_async`: `Control.Exception` sync/async exceptions, `mask`/`bracket`/`catches`, `timeout`
//! - `rw_ffi_bytes`: `Foreign.Storable`, `ForeignPtr`, `StablePtr`, `ByteArray#`, C FFI (libc/libm)
//! - `rw_generics_deriving_rt`: runtime `GHC.Generics`, `Data.Typeable`, `Data.Data`, `DerivingVia`, `Read`/`Show`
//! - `rw_numeric_float_bits`: IEEE-754 floats & bit casts, `Data.Ratio`, big `Integer`/`Natural`, fixed-width wraparound

use crate::gen_realworld::{gen_int_list, lit_i64, ProgramSpec};
use crate::rng::Rng;

// ---------------------------------------------------------------------------
// 8. Template Haskell: quotes, splices, typed TH, reify, DeriveLift
// ---------------------------------------------------------------------------

pub(crate) fn gen_template_haskell(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 2) {
        // Variant A: [|...|], [d|...|], [t|...|], [p|...|], $(...), $$(...), DeriveLift
        0 => {
            let k1 = rng.range_i64(2, 13);
            let k2 = rng.range_i64(-15, 15);
            let k3 = rng.range_i64(1, 9);
            let off = rng.range_i64(3, 25);
            let x0 = rng.range_i64(-12, 18);

            let th_lib = format!(
                concat!(
                    "{{-# LANGUAGE TemplateHaskell, DeriveLift #-}}\n",
                    "module THLib where\n\n",
                    "import Language.Haskell.TH\n",
                    "import Language.Haskell.TH.Syntax (Lift(..))\n\n",
                    "data Cfg = Cfg Int Bool String deriving (Eq, Show, Lift)\n\n",
                    "mkLinExpr :: Int -> Int -> Q Exp\n",
                    "mkLinExpr a b = [| \\x -> x * a + b |]\n\n",
                    "mkTypedQuad :: Int -> Code Q (Int -> Int)\n",
                    "mkTypedQuad k = [|| \\x -> x * x + k * x ||]\n\n",
                    "mkPairType :: Q Type\n",
                    "mkPairType = [t| (Int, Bool) |]\n\n",
                    "mkTruePairPat :: Q Pat\n",
                    "mkTruePairPat = [p| (_, True) |]\n\n",
                    "mkHelperDecls :: Int -> Q [Dec]\n",
                    "mkHelperDecls off =\n",
                    "  let offE = litE (integerL (fromIntegral off))\n",
                    "  in [d|\n",
                    "       data GenBox = GenBox Int Int deriving (Eq, Show)\n",
                    "       class HasScore a where\n",
                    "         scoreOf :: a -> Int\n",
                    "       instance HasScore GenBox where\n",
                    "         scoreOf (GenBox a b) = a * 3 + b + $(offE)\n",
                    "     |]\n",
                ),
            );

            let main_hs = format!(
                concat!(
                    "{{-# LANGUAGE TemplateHaskell #-}}\n",
                    "module Main where\n\n",
                    "import Language.Haskell.TH.Syntax (Lift(..))\n",
                    "import THLib\n\n",
                    "$(mkHelperDecls {off})\n\n",
                    "pairVal :: $(mkPairType)\n",
                    "pairVal = ({k1}, True)\n\n",
                    "liftedCfg :: Cfg\n",
                    "liftedCfg = $(lift (Cfg ({k1} :: Int) True \"cfg\"))\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let f1 = $(mkLinExpr {k1} {k2}) :: Int -> Int\n",
                    "      f2 = $$(mkTypedQuad {k3})\n",
                    "      m = case pairVal of {{ $(mkTruePairPat) -> (1 :: Int); _ -> 0 }}\n",
                    "      gb = GenBox {k1} {k2}\n",
                    "  print (f1 {x0}, f2 {x0}, m, scoreOf gb, liftedCfg)\n",
                ),
                off = lit_i64(off),
                k1 = lit_i64(k1),
                k2 = lit_i64(k2),
                k3 = lit_i64(k3),
                x0 = lit_i64(x0),
            );

            ProgramSpec {
                category: "rw_template_haskell",
                files: vec![("THLib.hs".into(), th_lib), ("Main.hs".into(), main_hs)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "template-haskell".into()],
                run_args: Vec::new(),
            }
        }
        // Variant B: reify on ADTs, classes, instances (reifyInstances), and type families
        1 => {
            let k1 = rng.range_i64(1, 20);
            let k2 = rng.range_i64(2, 15);

            let th_lib = String::from(concat!(
                "{-# LANGUAGE TemplateHaskell, TypeFamilies #-}\n",
                "module THLib where\n\n",
                "import Language.Haskell.TH\n\n",
                "data Shape = Circle Int | Rect Int Int | Point deriving (Eq, Show)\n\n",
                "class Tag a where\n",
                "  tagVal :: a -> Int\n\n",
                "instance Tag Int where\n",
                "  tagVal x = x\n\n",
                "instance Tag Bool where\n",
                "  tagVal b = if b then 1 else 0\n\n",
                "type family Mapped a where\n",
                "  Mapped Int = Bool\n",
                "  Mapped a   = Int\n\n",
                "reifySummary :: Name -> Name -> Name -> Q Exp\n",
                "reifySummary dtName clsName famName = do\n",
                "  i1 <- reify dtName\n",
                "  let nCons = case i1 of\n",
                "        TyConI (DataD _ _ _ _ cs _)   -> length cs\n",
                "        TyConI (NewtypeD _ _ _ _ _ _) -> 1\n",
                "        _                             -> -1\n",
                "  i2 <- reify clsName\n",
                "  let nInsts = case i2 of\n",
                "        ClassI _ insts -> length insts\n",
                "        _              -> -1\n",
                "  i3 <- reify famName\n",
                "  let isFam = case i3 of\n",
                "        FamilyI _ _ -> True\n",
                "        _           -> False\n",
                "  showInsts <- reifyInstances ''Show [ConT ''Int]\n",
                "  let hasShow = not (null showInsts)\n",
                "  [| (nCons, nInsts, isFam, hasShow) |]\n",
            ));

            let main_hs = format!(
                concat!(
                    "{{-# LANGUAGE TemplateHaskell, TypeFamilies #-}}\n",
                    "module Main where\n\n",
                    "import THLib\n\n",
                    "data LocalT = L1 Int | L2 Bool | L3 | L4 Int Int deriving (Eq, Show)\n\n",
                    "instance Tag Shape where\n",
                    "  tagVal (Circle r) = r\n",
                    "  tagVal (Rect w h) = w + h\n",
                    "  tagVal Point      = 0\n\n",
                    "$(pure [])\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let s1 = $(reifySummary ''Shape ''Tag ''Mapped)\n",
                    "      s2 = $(reifySummary ''LocalT ''Tag ''Mapped)\n",
                    "  print (s1, s2, tagVal (Rect {k1} {k2}), tagVal True)\n",
                ),
                k1 = lit_i64(k1),
                k2 = lit_i64(k2),
            );

            ProgramSpec {
                category: "rw_template_haskell",
                files: vec![("THLib.hs".into(), th_lib), ("Main.hs".into(), main_hs)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "template-haskell".into()],
                run_args: Vec::new(),
            }
        }
        // Variant C: TH AST construction (LamE/TupP/VarP/WildP/VarE) + generated data/funcs + DeriveLift
        _ => {
            let k1 = rng.range_i64(2, 15);
            let k2 = rng.range_i64(3, 12);
            let idx = rng.range_usize(0, 3);
            let a = rng.range_i64(-20, 20);
            let b = rng.range_i64(-20, 20);
            let c = rng.range_i64(-20, 20);
            let d = rng.range_i64(-20, 20);

            let th_lib = String::from(concat!(
                "{-# LANGUAGE TemplateHaskell, DeriveLift #-}\n",
                "module THLib where\n\n",
                "import Language.Haskell.TH\n",
                "import Language.Haskell.TH.Syntax (Lift(..))\n\n",
                "data Spec = Spec { spBase :: Int, spMul :: Int, spTag :: String }\n",
                "  deriving (Eq, Show, Lift)\n\n",
                "genSpecModule :: Spec -> Q [Dec]\n",
                "genSpecModule sp = [d|\n",
                "  data GenRec = GenRec Int String deriving (Eq, Show)\n",
                "  runSpec :: Int -> GenRec\n",
                "  runSpec x =\n",
                "    let s = $(lift sp)\n",
                "    in GenRec (spBase s + x * spMul s) (spTag s)\n",
                "  |]\n\n",
                "projTuple :: Int -> Int -> Q Exp\n",
                "projTuple arity idx = do\n",
                "  let xName = mkName \"sel\"\n",
                "      pats = [if i == idx then VarP xName else WildP | i <- [0 .. arity - 1]]\n",
                "  pure (LamE [TupP pats] (VarE xName))\n",
            ));

            let main_hs = format!(
                concat!(
                    "{{-# LANGUAGE TemplateHaskell #-}}\n",
                    "module Main where\n\n",
                    "import THLib\n\n",
                    "$(genSpecModule (Spec {k1} {k2} \"spec\"))\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let sel :: (Int, Int, Int, Int) -> Int\n",
                    "      sel = $(projTuple 4 {idx})\n",
                    "      v = sel ({a}, {b}, {c}, {d})\n",
                    "  print (v, runSpec v, runSpec {k1})\n",
                ),
                k1 = lit_i64(k1),
                k2 = lit_i64(k2),
                idx = idx,
                a = lit_i64(a),
                b = lit_i64(b),
                c = lit_i64(c),
                d = lit_i64(d),
            );

            ProgramSpec {
                category: "rw_template_haskell",
                files: vec![("THLib.hs".into(), th_lib), ("Main.hs".into(), main_hs)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "template-haskell".into()],
                run_args: Vec::new(),
            }
        }
    }
}

// ---------------------------------------------------------------------------
// 9. Exceptions & deterministic async exceptions / timeout
// ---------------------------------------------------------------------------

pub(crate) fn gen_exceptions_async(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 2) {
        // Variant A: catches + Handler + ArithException/ErrorCall/PatternMatchFail + custom Exception + finally/onException/bracket
        0 => {
            let k = rng.range_i64(3, 25);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE ScopedTypeVariables #-}}\n",
                    "module Main where\n\n",
                    "import Control.Exception\n",
                    "  ( ArithException(..)\n",
                    "  , ErrorCall\n",
                    "  , Exception\n",
                    "  , Handler(..)\n",
                    "  , PatternMatchFail\n",
                    "  , bracket\n",
                    "  , catch\n",
                    "  , catches\n",
                    "  , evaluate\n",
                    "  , finally\n",
                    "  , onException\n",
                    "  , throwIO\n",
                    "  )\n",
                    "import Data.IORef (modifyIORef', newIORef, readIORef)\n",
                    "import Data.Typeable (Typeable)\n\n",
                    "data AppEx = AppEx Int String deriving (Eq, Show, Typeable)\n",
                    "instance Exception AppEx\n\n",
                    "runWithHandlers :: IO String -> IO String\n",
                    "runWithHandlers act =\n",
                    "  catches act\n",
                    "    [ Handler (\\e -> pure (if (e :: ArithException) == DivideByZero then \"div0\" else \"arith\"))\n",
                    "    , Handler (\\(AppEx n s) -> pure (\"app:\" ++ show n ++ \":\" ++ s))\n",
                    "    , Handler (\\(_ :: PatternMatchFail) -> pure \"patfail\")\n",
                    "    , Handler (\\(_ :: ErrorCall) -> pure \"errcall\")\n",
                    "    ]\n\n",
                    "partialPat :: Maybe Int -> Int\n",
                    "partialPat (Just x) = x\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  r1 <- runWithHandlers (show <$> evaluate (({k} :: Int) `div` 0))\n",
                    "  r2 <- runWithHandlers (show <$> evaluate (error \"boom\" :: Int))\n",
                    "  r3 <- runWithHandlers (show <$> evaluate (partialPat Nothing))\n",
                    "  r4 <- runWithHandlers (throwIO (AppEx {k} \"custom\") >> pure \"never\")\n",
                    "  logRef <- newIORef ([] :: [String])\n",
                    "  vOk <- (pure ({k} + 1 :: Int) `onException` modifyIORef' logRef (\"onExOk\" :))\n",
                    "           `finally` modifyIORef' logRef (\"finOk\" :)\n",
                    "  vFail <- catch\n",
                    "    ((bracket\n",
                    "        (modifyIORef' logRef (\"acq\" :) >> pure ({k} :: Int))\n",
                    "        (\\x -> modifyIORef' logRef ((\"rel:\" ++ show x) :))\n",
                    "        (\\x -> (throwIO (AppEx x \"inB\") >> pure (0 :: Int))\n",
                    "                 `onException` modifyIORef' logRef (\"onExFail\" :)))\n",
                    "       `finally` modifyIORef' logRef (\"finFail\" :))\n",
                    "    (\\(AppEx c _) -> pure (c * 2))\n",
                    "  evLog <- reverse <$> readIORef logRef\n",
                    "  print (r1, r2, r3, r4, vOk, vFail, evLog)\n",
                ),
                k = lit_i64(k),
            );
            ProgramSpec::single("rw_exceptions_async", src)
        }
        // Variant B: Deterministic forkIO + MVar handshake + throwTo async exception inside mask/bracket + uninterruptibleMask
        1 => {
            let k = rng.range_i64(5, 30);
            let use_threaded = rng.pct(50);
            let mut extra_flags = Vec::new();
            let mut run_args = Vec::new();
            if use_threaded {
                extra_flags.push("-threaded".into());
                run_args.extend(["+RTS".into(), "-N2".into(), "-RTS".into()]);
            }
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)\n",
                    "import Control.Exception\n",
                    "  ( Exception\n",
                    "  , bracket\n",
                    "  , catch\n",
                    "  , mask\n",
                    "  , throwTo\n",
                    "  , uninterruptibleMask\n",
                    "  )\n",
                    "import Data.IORef (modifyIORef', newIORef, readIORef)\n",
                    "import Data.Typeable (Typeable)\n\n",
                    "data CancelEx = CancelEx Int deriving (Eq, Show, Typeable)\n",
                    "instance Exception CancelEx\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  ready <- newEmptyMVar\n",
                    "  block <- newEmptyMVar\n",
                    "  done  <- newEmptyMVar\n",
                    "  logRef <- newIORef ([] :: [Int])\n",
                    "  tid <- forkIO $ do\n",
                    "    res <- catch\n",
                    "      (mask $ \\restore -> do\n",
                    "        modifyIORef' logRef (1 :)\n",
                    "        bracket\n",
                    "          (do {{ modifyIORef' logRef (2 :); putMVar ready (); pure (10 :: Int) }})\n",
                    "          (\\r -> modifyIORef' logRef ((r + 3) :))\n",
                    "          (\\_ -> restore (takeMVar block >> pure (99 :: Int))))\n",
                    "      (\\(CancelEx c) -> do\n",
                    "        modifyIORef' logRef ((c + 100) :)\n",
                    "        pure (c * 2))\n",
                    "    putMVar done res\n",
                    "  takeMVar ready\n",
                    "  throwTo tid (CancelEx {k})\n",
                    "  finalRes <- takeMVar done\n",
                    "  umVal <- uninterruptibleMask $ \\restore -> restore (pure ({k} + 7 :: Int))\n",
                    "  events <- reverse <$> readIORef logRef\n",
                    "  print (finalRes, umVal, events)\n",
                ),
                k = lit_i64(k),
            );
            ProgramSpec {
                category: "rw_exceptions_async",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags,
                run_args,
            }
        }
        // Variant C: System.Timeout.timeout (deterministic branches) + uninterruptibleMask + nested bracket
        _ => {
            let n = rng.range_i64(200, 800);
            let k = rng.range_i64(2, 15);
            let use_threaded = rng.pct(50);
            let mut extra_flags = Vec::new();
            let mut run_args = Vec::new();
            if use_threaded {
                extra_flags.push("-threaded".into());
                run_args.extend(["+RTS".into(), "-N2".into(), "-RTS".into()]);
            }
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import Control.Concurrent (newEmptyMVar, takeMVar)\n",
                    "import Control.Exception (bracket, evaluate, uninterruptibleMask_)\n",
                    "import Data.IORef (modifyIORef', newIORef, readIORef)\n",
                    "import Data.List (foldl')\n",
                    "import System.Timeout (timeout)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  tNeg  <- timeout (-1) (pure ({k} * 3 :: Int))\n",
                    "  tZero <- timeout 0 (pure ({k} * 5 :: Int))\n",
                    "  tFast <- timeout 2000000 $ evaluate $ foldl' (\\acc x -> acc + x * {k}) (0 :: Int) [1 .. {n}]\n",
                    "  cleanRef <- newIORef (0 :: Int)\n",
                    "  tExpire <- timeout 50000 $ bracket\n",
                    "    (modifyIORef' cleanRef (+ 1) >> newEmptyMVar)\n",
                    "    (\\_ -> uninterruptibleMask_ (modifyIORef' cleanRef (+ 10)))\n",
                    "    (\\mv -> takeMVar mv :: IO Int)\n",
                    "  cVal <- readIORef cleanRef\n",
                    "  print (tNeg, tZero, tFast, tExpire, cVal)\n",
                ),
                k = lit_i64(k),
                n = n,
            );
            ProgramSpec {
                category: "rw_exceptions_async",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags,
                run_args,
            }
        }
    }
}

// ---------------------------------------------------------------------------
// 10. FFI, Storable, ForeignPtr, StablePtr, ByteArray#, libc/libm ccall
// ---------------------------------------------------------------------------

pub(crate) fn gen_ffi_bytes(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 2) {
        // Variant A: Foreign.Storable across Int8..64, Word8..64, Float, Double + alloca/allocaBytes/withArray/peekArray
        0 => {
            let k = rng.range_i64(3, 40);
            let n = rng.range_usize(6, 12);
            let xs = gen_int_list(rng, n, -50, 50);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE ScopedTypeVariables #-}}\n",
                    "module Main where\n\n",
                    "import Data.Int (Int8, Int16, Int32, Int64)\n",
                    "import Data.Word (Word8, Word16, Word32, Word64)\n",
                    "import Foreign.Marshal.Alloc (alloca, allocaBytes)\n",
                    "import Foreign.Marshal.Array (peekArray, withArray)\n",
                    "import Foreign.Ptr (Ptr)\n",
                    "import Foreign.Storable (peek, peekByteOff, peekElemOff, poke, pokeByteOff, pokeElemOff)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  stRes <- allocaBytes 64 $ \\p -> do\n",
                    "    pokeByteOff p 0  (fromIntegral ({k} - 20) :: Int8)\n",
                    "    pokeByteOff p 2  (fromIntegral ({k} * 100) :: Int16)\n",
                    "    pokeByteOff p 4  (fromIntegral ({k} * 100000) :: Int32)\n",
                    "    pokeByteOff p 8  (fromIntegral ({k} * 1000000007) :: Int64)\n",
                    "    pokeByteOff p 16 (fromIntegral ({k} + 180) :: Word8)\n",
                    "    pokeByteOff p 18 (fromIntegral ({k} * 513) :: Word16)\n",
                    "    pokeByteOff p 20 (fromIntegral ({k} * 70001) :: Word32)\n",
                    "    pokeByteOff p 24 (fromIntegral ({k} * 100000000003) :: Word64)\n",
                    "    pokeByteOff p 32 ((fromIntegral {k} * 0.25 + 1.5) :: Float)\n",
                    "    pokeByteOff p 40 ((fromIntegral {k} * 0.125 - 3.25) :: Double)\n",
                    "    v1  <- peekByteOff p 0  :: IO Int8\n",
                    "    v2  <- peekByteOff p 2  :: IO Int16\n",
                    "    v3  <- peekByteOff p 4  :: IO Int32\n",
                    "    v4  <- peekByteOff p 8  :: IO Int64\n",
                    "    v5  <- peekByteOff p 16 :: IO Word8\n",
                    "    v6  <- peekByteOff p 18 :: IO Word16\n",
                    "    v7  <- peekByteOff p 20 :: IO Word32\n",
                    "    v8  <- peekByteOff p 24 :: IO Word64\n",
                    "    v9  <- peekByteOff p 32 :: IO Float\n",
                    "    v10 <- peekByteOff p 40 :: IO Double\n",
                    "    pure ((v1, v2, v3, v4), (v5, v6, v7, v8), (v9, v10))\n",
                    "  alRes <- alloca $ \\(p :: Ptr Int64) -> do\n",
                    "    poke p (fromIntegral ({k} * 97))\n",
                    "    x <- peek p\n",
                    "    poke p (x + 11)\n",
                    "    peek p\n",
                    "  let arrIn = map fromIntegral ({xs} :: [Int]) :: [Int32]\n",
                    "  arrOut <- withArray arrIn $ \\ptr -> do\n",
                    "    v0 <- peekElemOff ptr 0\n",
                    "    pokeElemOff ptr 0 (v0 + fromIntegral {k})\n",
                    "    peekArray (length arrIn) ptr\n",
                    "  print (stRes, alRes, arrOut)\n",
                ),
                k = lit_i64(k),
                xs = xs,
            );
            ProgramSpec::single("rw_ffi_bytes", src)
        }
        // Variant B: ForeignPtr + StablePtr + GHC.Exts ByteArray#/MutableByteArray#/indexIntArray#/writeIntArray# via ST
        1 => {
            let n = rng.range_i64(16, 48);
            let k = rng.range_i64(3, 23);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns, MagicHash, UnboxedTuples #-}}\n",
                    "module Main where\n\n",
                    "import Control.Monad (forM_)\n",
                    "import Control.Monad.ST (runST)\n",
                    "import Data.Int (Int64)\n",
                    "import Data.Word (Word32)\n",
                    "import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)\n",
                    "import Foreign.StablePtr (deRefStablePtr, freeStablePtr, newStablePtr)\n",
                    "import Foreign.Storable (peekByteOff, pokeByteOff)\n",
                    "import GHC.Exts\n",
                    "import GHC.ST (ST(..))\n\n",
                    "data Payload = Payload !Int !String deriving (Eq, Show)\n\n",
                    "stByteArraySum :: Int -> Int -> Int\n",
                    "stByteArraySum (I# len#) (I# k#) = runST $ ST $ \\s0 ->\n",
                    "  case newByteArray# (len# *# 8#) s0 of\n",
                    "    (# s1, mba #) ->\n",
                    "      let fill i s\n",
                    "            | isTrue# (i >=# len#) = s\n",
                    "            | otherwise =\n",
                    "                let !v = i *# k# +# 7#\n",
                    "                in fill (i +# 1#) (writeIntArray# mba i v s)\n",
                    "          s2 = fill 0# s1\n",
                    "      in case unsafeFreezeByteArray# mba s2 of\n",
                    "           (# s3, ba #) ->\n",
                    "             let accLoop i acc\n",
                    "                   | isTrue# (i >=# len#) = I# acc\n",
                    "                   | otherwise = accLoop (i +# 1#) (acc +# indexIntArray# ba i)\n",
                    "             in (# s3, accLoop 0# 0# #)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  fp <- mallocForeignPtrBytes 64\n",
                    "  fpRes <- withForeignPtr fp $ \\ptr -> do\n",
                    "    forM_ [0 .. 7 :: Int] $ \\i ->\n",
                    "      pokeByteOff ptr (i * 4) (fromIntegral ((i + 1) * {k}) :: Word32)\n",
                    "    ws <- mapM (\\i -> peekByteOff ptr (i * 4) :: IO Word32) [0 .. 7 :: Int]\n",
                    "    pokeByteOff ptr 32 (fromIntegral ({k} * 100003) :: Int64)\n",
                    "    i64 <- peekByteOff ptr 32 :: IO Int64\n",
                    "    pure (ws, i64)\n",
                    "  sp <- newStablePtr (Payload {k} (\"sp_\" ++ show ({k} :: Int)))\n",
                    "  val <- deRefStablePtr sp\n",
                    "  freeStablePtr sp\n",
                    "  let baRes = stByteArraySum {n} {k}\n",
                    "  print (fpRes, val, baRes)\n",
                ),
                k = lit_i64(k),
                n = n,
            );
            ProgramSpec::single("rw_ffi_bytes", src)
        }
        // Variant C: foreign import ccall (safe & unsafe) to libc/libm: abs, labs, strlen, memcmp, floor, sqrt
        _ => {
            let k1 = rng.range_i64(-500, -1);
            let k2 = rng.range_i64(2, 30);
            let s1_len = rng.range_usize(3, 12);
            let s1: String = (0..s1_len)
                .map(|i| (b'a' + ((k2 as usize + i * 3) % 26) as u8) as char)
                .collect();
            let s2: String = (0..s1_len)
                .map(|i| (b'a' + ((k2 as usize + i * 3 + usize::from(i == s1_len - 1)) % 26) as u8) as char)
                .collect();
            let src = format!(
                concat!(
                    "{{-# LANGUAGE ForeignFunctionInterface #-}}\n",
                    "module Main where\n\n",
                    "import Foreign.C.String (CString, withCString)\n",
                    "import Foreign.C.Types (CDouble(..), CInt(..), CLong(..), CSize(..))\n\n",
                    "foreign import ccall unsafe \"stdlib.h abs\"   c_abs    :: CInt -> CInt\n",
                    "foreign import ccall unsafe \"stdlib.h labs\"  c_labs   :: CLong -> CLong\n",
                    "foreign import ccall safe   \"string.h strlen\" c_strlen :: CString -> IO CSize\n",
                    "foreign import ccall unsafe \"string.h memcmp\" c_memcmp :: CString -> CString -> CSize -> IO CInt\n",
                    "foreign import ccall unsafe \"math.h floor\"   c_floor  :: CDouble -> CDouble\n",
                    "foreign import ccall unsafe \"math.h sqrt\"    c_sqrt   :: CDouble -> CDouble\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let a1 = c_abs (fromIntegral ({k1} :: Int))\n",
                    "      a2 = c_labs (fromIntegral (({k1} :: Int) * 1000003))\n",
                    "      fl = c_floor (realToFrac (fromIntegral ({k2} :: Int) + (0.75 :: Double)))\n",
                    "      sq = c_sqrt (realToFrac (fromIntegral (({k2} :: Int) * ({k2} :: Int)) :: Double))\n",
                    "  (len1, cmpEq, cmpNe) <- withCString \"{s1}\" $ \\p1 ->\n",
                    "    withCString \"{s2}\" $ \\p2 -> do\n",
                    "      l1 <- c_strlen p1\n",
                    "      ce <- c_memcmp p1 p1 l1\n",
                    "      cn <- c_memcmp p1 p2 l1\n",
                    "      pure (l1, signum ce, signum cn)\n",
                    "  print (a1, a2, len1, cmpEq, cmpNe, fl, sq)\n",
                ),
                k1 = lit_i64(k1),
                k2 = lit_i64(k2),
                s1 = s1,
                s2 = s2,
            );
            ProgramSpec::single("rw_ffi_bytes", src)
        }
    }
}

// ---------------------------------------------------------------------------
// 11. Runtime Generics, Data.Typeable, Data.Data, DerivingVia, Read/Show
// ---------------------------------------------------------------------------

pub(crate) fn gen_generics_deriving_rt(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 2) {
        // Variant A: GHC.Generics generic fold/size/field-count/serialization using K1/M1/(:*:)/(:+:)/U1
        0 => {
            let k1 = rng.range_i64(-30, 30);
            let k2 = rng.range_i64(1, 50);
            let flag = if rng.pct(50) { "True" } else { "False" };
            let src = format!(
                concat!(
                    "{{-# LANGUAGE DeriveGeneric, FlexibleContexts, FlexibleInstances, TypeOperators #-}}\n",
                    "module Main where\n\n",
                    "import GHC.Generics\n\n",
                    "class GMeta f where\n",
                    "  gFields :: f p -> Int\n",
                    "  gTokens :: f p -> [String]\n\n",
                    "instance GMeta U1 where\n",
                    "  gFields U1 = 0\n",
                    "  gTokens U1 = [\"U1\"]\n\n",
                    "instance Show c => GMeta (K1 i c) where\n",
                    "  gFields (K1 _) = 1\n",
                    "  gTokens (K1 x) = [show x]\n\n",
                    "instance GMeta f => GMeta (M1 i t f) where\n",
                    "  gFields (M1 x) = gFields x\n",
                    "  gTokens (M1 x) = gTokens x\n\n",
                    "instance (GMeta a, GMeta b) => GMeta (a :*: b) where\n",
                    "  gFields (a :*: b) = gFields a + gFields b\n",
                    "  gTokens (a :*: b) = gTokens a ++ gTokens b\n\n",
                    "instance (GMeta a, GMeta b) => GMeta (a :+: b) where\n",
                    "  gFields (L1 a) = gFields a\n",
                    "  gFields (R1 b) = gFields b\n",
                    "  gTokens (L1 a) = \"L\" : gTokens a\n",
                    "  gTokens (R1 b) = \"R\" : gTokens b\n\n",
                    "fieldCount :: (Generic a, GMeta (Rep a)) => a -> Int\n",
                    "fieldCount = gFields . from\n\n",
                    "serializeG :: (Generic a, GMeta (Rep a)) => a -> [String]\n",
                    "serializeG = gTokens . from\n\n",
                    "data Entry\n",
                    "  = EEmpty\n",
                    "  | EPair Int Bool\n",
                    "  | ERec {{ eId :: Int, eTag :: String, eSub :: Maybe Int }}\n",
                    "  deriving (Eq, Show, Generic)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let es = [EEmpty, EPair {k1} {flag}, ERec {k2} \"item\" (Just {k1})]\n",
                    "      counts = map fieldCount es\n",
                    "      toks   = map serializeG es\n",
                    "      rtOk   = all (\\e -> to (from e) == e) es\n",
                    "  print (counts, toks, rtOk)\n",
                ),
                k1 = lit_i64(k1),
                k2 = lit_i64(k2),
                flag = flag,
            );
            ProgramSpec::single("rw_generics_deriving_rt", src)
        }
        // Variant B: Data.Typeable (cast, eqT, typeRep) + Data.Data (gmapT, gfoldl, toConstr, dataTypeOf)
        1 => {
            let k1 = rng.range_i64(1, 20);
            let k2 = rng.range_i64(-15, 15);
            let delta = rng.range_i64(2, 9);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE DeriveDataTypeable, RankNTypes, ScopedTypeVariables, TypeApplications #-}}\n",
                    "module Main where\n\n",
                    "import Data.Data (Data, dataTypeName, dataTypeOf, gfoldl, gmapT, showConstr, toConstr)\n",
                    "import Data.Maybe (isJust)\n",
                    "import Data.Proxy (Proxy(..))\n",
                    "import Data.Typeable (Typeable, (:~:)(Refl), cast, eqT, typeRep)\n\n",
                    "data Ast\n",
                    "  = ALit Int\n",
                    "  | AAdd Ast Ast\n",
                    "  | ANeg Ast\n",
                    "  | ANote String Ast\n",
                    "  deriving (Eq, Show, Data, Typeable)\n\n",
                    "newtype Cnt a = Cnt {{ unCnt :: Int }}\n\n",
                    "countTree :: Data a => a -> Int\n",
                    "countTree x = 1 + unCnt (gfoldl (\\(Cnt n) d -> Cnt (n + countTree d)) (\\_ -> Cnt 0) x)\n\n",
                    "incInts :: Data a => Int -> a -> a\n",
                    "incInts d x = case cast x of\n",
                    "  Just (n :: Int) -> case cast (n + d) of\n",
                    "    Just y  -> y\n",
                    "    Nothing -> x\n",
                    "  Nothing -> gmapT (incInts d) x\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let t = AAdd (ALit {k1}) (ANote \"hi\" (ANeg (ALit {k2})))\n",
                    "      t' = incInts {delta} t\n",
                    "      eqSame = case eqT @Int @Int of {{ Just Refl -> True; Nothing -> False }}\n",
                    "      eqDiff = isJust (eqT @Int @Bool)\n",
                    "      trName = show (typeRep (Proxy :: Proxy Ast))\n",
                    "      cName  = showConstr (toConstr t)\n",
                    "      dtName = dataTypeName (dataTypeOf t)\n",
                    "  print (t', countTree t, eqSame, eqDiff, trName, cName, dtName)\n",
                ),
                k1 = lit_i64(k1),
                k2 = lit_i64(k2),
                delta = lit_i64(delta),
            );
            ProgramSpec::single("rw_generics_deriving_rt", src)
        }
        // Variant C: DerivingVia + DeriveFunctor/Foldable/Traversable + StandaloneDeriving + Read/Show round-trips
        _ => {
            let k1 = rng.range_i64(-20, 20);
            let k2 = rng.range_i64(-20, 20);
            let k3 = rng.range_i64(1, 25);
            let flag = if rng.pct(50) { "True" } else { "False" };
            let src = format!(
                concat!(
                    "{{-# LANGUAGE DerivingVia, DeriveFunctor, DeriveFoldable, DeriveTraversable, StandaloneDeriving #-}}\n",
                    "module Main where\n\n",
                    "import Data.Foldable (toList)\n",
                    "import Data.Monoid (Sum(..))\n\n",
                    "data InfixTree a\n",
                    "  = Leaf a\n",
                    "  | InfixTree a :^: InfixTree a\n",
                    "  deriving (Eq, Ord, Functor, Foldable, Traversable)\n",
                    "infixr 5 :^:\n\n",
                    "deriving instance Show a => Show (InfixTree a)\n",
                    "deriving instance Read a => Read (InfixTree a)\n\n",
                    "data RecBox a = RecBox\n",
                    "  {{ rbKey  :: Int\n",
                    "  , rbFlag :: Bool\n",
                    "  , rbTree :: InfixTree a\n",
                    "  }} deriving (Eq, Show, Read, Functor, Foldable, Traversable)\n\n",
                    "newtype AccInt = AccInt Int\n",
                    "  deriving (Eq, Ord, Show)\n",
                    "  deriving (Semigroup, Monoid) via (Sum Int)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let tr = Leaf {k1} :^: (Leaf {k2} :^: Leaf {k3}) :: InfixTree Int\n",
                    "      box = RecBox {k3} {flag} tr\n",
                    "      box2 = fmap (* 2) box\n",
                    "      trav = traverse (\\x -> Just (x + 1)) box2\n",
                    "      viaSum = foldMap AccInt box\n",
                    "      rtTree = (read (show tr) :: InfixTree Int) == tr\n",
                    "      rtBox  = (read (show box) :: RecBox Int) == box\n",
                    "  print (toList box2, toList <$> trav, viaSum, rtTree, rtBox)\n",
                ),
                k1 = lit_i64(k1),
                k2 = lit_i64(k2),
                k3 = lit_i64(k3),
                flag = flag,
            );
            ProgramSpec::single("rw_generics_deriving_rt", src)
        }
    }
}

// ---------------------------------------------------------------------------
// 12. IEEE-754 floats & bit casts, Data.Ratio, big Integer/Natural, fixed-width wraparound
// ---------------------------------------------------------------------------

pub(crate) fn gen_numeric_float_bits(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 2) {
        // Variant A: IEEE-754 Double/Float edge cases + encodeFloat/decodeFloat + GHC.Float bit casts
        0 => {
            let k = rng.range_i64(1, 30);
            let exp_k = rng.range_i64(-12, 12);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import GHC.Float\n",
                    "  ( castDoubleToWord64\n",
                    "  , castFloatToWord32\n",
                    "  , castWord32ToFloat\n",
                    "  , castWord64ToDouble\n",
                    "  )\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let negZ_d = (-0.0) :: Double\n",
                    "      posZ_d = 0.0 :: Double\n",
                    "      negZ_f = (-0.0) :: Float\n",
                    "      nan_d  = (0.0 / 0.0) :: Double\n",
                    "      nan_f  = (0.0 / 0.0) :: Float\n",
                    "      inf_d  = (1.0 / 0.0) :: Double\n",
                    "      ninf_d = ((-1.0) / 0.0) :: Double\n",
                    "      dVal   = (fromIntegral {k} * 0.125 + 1.5) :: Double\n",
                    "      fVal   = (fromIntegral {k} * 0.25 - 2.5) :: Float\n",
                    "      w64    = castDoubleToWord64 dVal\n",
                    "      w32    = castFloatToWord32 fVal\n",
                    "      rtD    = castWord64ToDouble w64 == dVal\n",
                    "      rtF    = castWord32ToFloat w32 == fVal\n",
                    "      (mD, eD) = decodeFloat dVal\n",
                    "      encOk  = encodeFloat mD eD == dVal\n",
                    "      enc2   = encodeFloat {k} {exp_k} :: Double\n",
                    "      denorm = isDenormalized (encodeFloat 1 (-1074) :: Double)\n",
                    "  print\n",
                    "    ( (isNegativeZero negZ_d, isNegativeZero posZ_d, isNegativeZero negZ_f)\n",
                    "    , (isNaN nan_d, isNaN nan_f, isInfinite inf_d, isInfinite ninf_d)\n",
                    "    , (castDoubleToWord64 negZ_d, castDoubleToWord64 inf_d, castDoubleToWord64 ninf_d)\n",
                    "    , (w64, w32, rtD, rtF, encOk)\n",
                    "    , (mD, eD, enc2, denorm)\n",
                    "    , (floatRadix dVal, floatDigits dVal, floatDigits fVal)\n",
                    "    )\n",
                ),
                k = lit_i64(k),
                exp_k = lit_i64(exp_k),
            );
            ProgramSpec::single("rw_numeric_float_bits", src)
        }
        // Variant B: Data.Ratio + big Integer/Natural bitwise ops, popCount, quotRem, divMod
        1 => {
            let a = rng.range_i64(-40, 40);
            let b = rng.range_i64(1, 29);
            let c = rng.range_i64(1, 37);
            let d = rng.range_i64(1, 23);
            let sh = rng.range_i64(5, 35);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import Data.Bits (popCount, shiftL, shiftR, xor, (.&.), (.|.))\n",
                    "import Data.Ratio (Rational, (%), denominator, numerator)\n",
                    "import Numeric.Natural (Natural)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let r1 = ({a} :: Integer) % ({b} :: Integer) :: Rational\n",
                    "      r2 = ({c} :: Integer) % ({d} :: Integer) :: Rational\n",
                    "      rSum  = r1 + r2\n",
                    "      rProd = r1 * recip r2 - abs r1\n",
                    "      bigA = ((1 :: Integer) `shiftL` 130) + fromIntegral ({c} * 1000003) + 0x5A5A5A5A5A5A\n",
                    "      bigB = ((1 :: Integer) `shiftL` 70) + fromIntegral ({d} * 999983) + 0x3C3C3C3C\n",
                    "      negA = negate bigA - 17\n",
                    "      bOps = (bigA .&. bigB, bigA .|. bigB, xor bigA bigB, shiftR bigA {sh}, popCount bigA)\n",
                    "      qr   = quotRem negA bigB\n",
                    "      dm   = divMod negA bigB\n",
                    "      natA = ((1 :: Natural) `shiftL` 129) + fromIntegral ({c} * 7919) + 0xF0F0F0F0\n",
                    "      natB = ((1 :: Natural) `shiftL` 66) + fromIntegral ({b} * 65537) + 0x1234567\n",
                    "      nOps = (natA .&. natB, xor natA natB, shiftR natA {sh}, popCount natA, quotRem natA natB)\n",
                    "  print\n",
                    "    ( (numerator rSum, denominator rSum)\n",
                    "    , (numerator rProd, denominator rProd, compare r1 r2)\n",
                    "    , bOps, qr, dm, nOps\n",
                    "    )\n",
                ),
                a = lit_i64(a),
                b = lit_i64(b),
                c = lit_i64(c),
                d = lit_i64(d),
                sh = sh,
            );
            ProgramSpec::single("rw_numeric_float_bits", src)
        }
        // Variant C: Fixed-width Int8..64 & Word8..64 wraparound, minBound/maxBound, rotateL/R, clz/ctz
        _ => {
            let k = rng.range_i64(1, 25);
            let rot = rng.range_i64(1, 7);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import Data.Bits\n",
                    "  ( complement\n",
                    "  , countLeadingZeros\n",
                    "  , countTrailingZeros\n",
                    "  , popCount\n",
                    "  , rotateL\n",
                    "  , rotateR\n",
                    "  , shiftL\n",
                    "  , shiftR\n",
                    "  )\n",
                    "import Data.Int (Int8, Int16, Int32, Int64)\n",
                    "import Data.Word (Word8, Word16, Word32, Word64)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let i8a  = (maxBound :: Int8) + fromIntegral {k}\n",
                    "      i8b  = (minBound :: Int8) - fromIntegral {k}\n",
                    "      i16a = (maxBound :: Int16) + fromIntegral ({k} * 3)\n",
                    "      i16b = (minBound :: Int16) - fromIntegral ({k} * 5)\n",
                    "      i32a = (maxBound :: Int32) + fromIntegral ({k} * 7)\n",
                    "      i32b = (minBound :: Int32) - fromIntegral ({k} * 11)\n",
                    "      i64a = (maxBound :: Int64) + fromIntegral ({k} * 13)\n",
                    "      i64b = (minBound :: Int64) - fromIntegral ({k} * 17)\n",
                    "      w8   = rotateL ((maxBound :: Word8) + fromIntegral {k}) {rot}\n",
                    "      w16  = rotateR ((0 :: Word16) - fromIntegral {k}) {rot}\n",
                    "      w32  = rotateL ((0 :: Word32) - fromIntegral ({k} * 19)) ({rot} + 5)\n",
                    "      w64  = rotateR ((maxBound :: Word64) + fromIntegral ({k} * 23)) ({rot} + 9)\n",
                    "      clz  = (countLeadingZeros w8, countLeadingZeros w16, countLeadingZeros w32, countLeadingZeros w64)\n",
                    "      ctz  = (countTrailingZeros (w8 `shiftL` 1), countTrailingZeros w16, countTrailingZeros w32, countTrailingZeros w64)\n",
                    "      bits = (popCount (complement w8), popCount (w32 `shiftR` 3), popCount w64)\n",
                    "  print ((i8a, i8b, i16a, i16b), (i32a, i32b, i64a, i64b), (w8, w16, w32, w64), clz, ctz, bits)\n",
                ),
                k = lit_i64(k),
                rot = rot,
            );
            ProgramSpec::single("rw_numeric_float_bits", src)
        }
    }
}
