//! Real-world standalone and multi-module Haskell program generator.
//!
//! Targets compiler and RTS subsystems heavily exercised by production Haskell
//! programs (e.g. pandoc, parsec, swarm, containers):
//! - Multi-module builds, `.hi` interfaces, cross-module INLINE/SPECIALIZE, orphans
//! - Unboxed tuples/sums (`TupleRet`/`SumRet`), sized Int/Word, `STUArray`, `ByteArray#`
//! - Monad transformer stacks (`mtl`, CPS parsers, Reader+State+Except, exceptions)
//! - Executable GADTs, existentials, TypeFamilies, `RankNTypes`, `DerivingVia`, `Coercible`
//! - Allocation-heavy persistent data structures, 10-constructor ADTs, lazy streams, GC
//! - Deterministic concurrency (`forkIO`, `MVar`, `STM`, `bracket`, `-threaded` + `-N2`)
//! - Boot-library pipelines (`array`, `stm`, `mtl`, `containers`, `bytestring`, `text`, `parsec`)

use std::fmt::Write as _;

use crate::rng::Rng;

#[derive(Clone, Debug)]
pub struct ProgramSpec {
    pub category: &'static str,
    /// Relative filename -> file source content. Always includes `main_file`.
    pub files: Vec<(String, String)>,
    pub main_file: String,
    /// Additional compiler flags (e.g. `-package array`, `-threaded`).
    pub extra_flags: Vec<String>,
    /// Additional runtime arguments (e.g. `+RTS`, `-N2`, `-RTS`).
    pub run_args: Vec<String>,
}

impl ProgramSpec {
    pub fn single(category: &'static str, src: String) -> Self {
        Self {
            category,
            files: vec![("Main.hs".into(), src)],
            main_file: "Main.hs".into(),
            extra_flags: Vec::new(),
            run_args: Vec::new(),
        }
    }

    /// Formats all files into a single deterministic text representation for
    /// `--emit` and saved `.hs` reproducers.
    pub fn render_combined(&self) -> String {
        let mut out = String::new();
        if !self.extra_flags.is_empty() {
            let _ = writeln!(out, "-- Extra flags: {}", self.extra_flags.join(" "));
        }
        if !self.run_args.is_empty() {
            let _ = writeln!(out, "-- Run args: {}", self.run_args.join(" "));
        }
        if self.files.len() == 1 {
            out.push_str(&self.files[0].1);
            return out;
        }
        for (name, body) in &self.files {
            let _ = writeln!(out, "-- ========== FILE: {name} ==========");
            out.push_str(body);
            if !body.ends_with('\n') {
                out.push('\n');
            }
        }
        out
    }
}

pub(crate) fn lit_i64(v: i64) -> String {
    if v < 0 {
        format!("({v})")
    } else {
        v.to_string()
    }
}

pub(crate) fn gen_int_list(rng: &mut Rng, len: usize, lo: i64, hi: i64) -> String {
    let mut parts = Vec::with_capacity(len);
    for _ in 0..len {
        parts.push(lit_i64(rng.range_i64(lo, hi)));
    }
    format!("[{}]", parts.join(", "))
}

// ---------------------------------------------------------------------------
// 1. Multi-module programs (LibA/LibB, .hs-boot recursion, RULES/orphans, PatSyns/COMPLETE)
// ---------------------------------------------------------------------------

fn gen_multimod(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 3) {
        0 => gen_multimod_classic(rng),
        1 => gen_multimod_hs_boot(rng),
        2 => gen_multimod_rules_orphans(rng),
        _ => gen_multimod_patsyns_families(rng),
    }
}

fn gen_multimod_classic(rng: &mut Rng) -> ProgramSpec {
    let use_three = rng.pct(55);
    let abstract_export = rng.pct(45);
    let inline_pragma = *rng.choose(&[
        "{-# INLINE stepAcc #-}\n",
        "{-# NOINLINE stepAcc #-}\n",
        "{-# INLINABLE stepAcc #-}\n",
        "",
    ]);
    let spec_pragma = if rng.pct(50) {
        "{-# SPECIALIZE foldMetric :: [Int] -> Int #-}\n"
    } else {
        ""
    };
    let use_unpack = if rng.pct(55) { "{-# UNPACK #-} " } else { "" };
    let k1 = rng.range_i64(1, 17);
    let k2 = rng.range_i64(2, 13);
    let k3 = rng.range_i64(1, 9);
    let n = rng.range_usize(6, 14);
    let xs = gen_int_list(rng, n, -25, 25);

    let box_export = if abstract_export {
        "Acc, mkAcc, unAcc"
    } else {
        "Acc(..), mkAcc, unAcc"
    };

    let lib_a = format!(
        concat!(
            "{{-# LANGUAGE BangPatterns, GADTs, PatternSynonyms, TypeFamilies #-}}\n",
            "module LibA\n",
            "  ( {box_export}\n",
            "  , Metric(..)\n",
            "  , foldMetric\n",
            "  , stepAcc\n",
            "  , pattern ZeroAcc\n",
            "  , familyEval\n",
            "  , Tag(..)\n",
            "  , ElemOf\n",
            "  ) where\n\n",
            "import Data.List (foldl')\n\n",
            "data Acc = Acc {use_unpack}!Int {use_unpack}!Int deriving (Eq, Ord, Show)\n\n",
            "mkAcc :: Int -> Int -> Acc\n",
            "mkAcc a b = Acc a b\n\n",
            "unAcc :: Acc -> (Int, Int)\n",
            "unAcc (Acc a b) = (a, b)\n\n",
            "pattern ZeroAcc :: Acc\n",
            "pattern ZeroAcc <- Acc 0 0 where\n",
            "  ZeroAcc = Acc 0 0\n\n",
            "class Metric a where\n",
            "  measure :: a -> Int\n",
            "  combine :: a -> a -> Int\n",
            "  combine x y = measure x * {k1} + measure y\n\n",
            "instance Metric Int where\n",
            "  measure n = n * {k2} - {k3}\n\n",
            "instance Metric Acc where\n",
            "  measure (Acc a b) = a * 3 - b * 2\n\n",
            "{spec_pragma}",
            "foldMetric :: Metric a => [a] -> Int\n",
            "foldMetric = foldl' (\\acc x -> acc + measure x) 0\n\n",
            "{inline_pragma}",
            "stepAcc :: Acc -> Int -> Acc\n",
            "stepAcc (Acc s c) x = Acc (s + x * {k1}) (c + if even x then 1 else 2)\n\n",
            "type family ElemOf a where\n",
            "  ElemOf [a] = a\n",
            "  ElemOf Acc = Int\n",
            "  ElemOf a   = a\n\n",
            "data Tag a where\n",
            "  TInt  :: Int -> Tag Int\n",
            "  TBool :: Bool -> Tag Bool\n",
            "  TPair :: Tag a -> Tag b -> Tag (a, b)\n\n",
            "familyEval :: Tag a -> a\n",
            "familyEval (TInt n)    = n + {k3}\n",
            "familyEval (TBool b)   = not b\n",
            "familyEval (TPair x y) = (familyEval x, familyEval y)\n",
        ),
        box_export = box_export,
        use_unpack = use_unpack,
        k1 = k1,
        k2 = k2,
        k3 = k3,
        spec_pragma = spec_pragma,
        inline_pragma = inline_pragma,
    );

    if use_three {
        let orphan_inst = if rng.pct(50) {
            "instance Metric Bool where\n  measure True  = 11\n  measure False = -4\n\n"
        } else {
            ""
        };
        let lib_b = format!(
            concat!(
                "{{-# LANGUAGE BangPatterns, PatternSynonyms #-}}\n",
                "module LibB\n",
                "  ( module LibA\n",
                "  , Wrap(..)\n",
                "  , runPipeline\n",
                "  ) where\n\n",
                "import Data.List (foldl')\n",
                "import LibA\n\n",
                "{orphan_inst}",
                "newtype Wrap = Wrap Int deriving (Eq, Show)\n\n",
                "instance Metric Wrap where\n",
                "  measure (Wrap n) = n * {k2} + 1\n\n",
                "{{-# INLINE runPipeline #-}}\n",
                "runPipeline :: [Int] -> (Int, (Int, Int), Bool)\n",
                "runPipeline ns =\n",
                "  let !finalAcc = foldl' stepAcc ZeroAcc ns\n",
                "      !m1 = foldMetric ns\n",
                "      !m2 = foldMetric (map Wrap ns)\n",
                "      !isZ = case finalAcc of {{ ZeroAcc -> True; _ -> False }}\n",
                "  in (m1 + m2 + combine finalAcc finalAcc, unAcc finalAcc, isZ)\n",
            ),
            orphan_inst = orphan_inst,
            k2 = k2,
        );

        let extra_bool = if orphan_inst.is_empty() {
            "0 :: Int"
        } else {
            "foldMetric [True, False, True, True]"
        };
        let main_hs = format!(
            concat!(
                "{{-# LANGUAGE BangPatterns #-}}\n",
                "module Main where\n\n",
                "import qualified LibA as A\n",
                "import LibB\n\n",
                "useFamily :: ElemOf [Int] -> ElemOf Acc\n",
                "useFamily x = x * 2 + 1\n\n",
                "main :: IO ()\n",
                "main = do\n",
                "  let xs = {xs} :: [Int]\n",
                "      res = runPipeline xs\n",
                "      g = A.familyEval (A.TPair (A.TInt {k1}) (A.TBool True))\n",
                "      b = {extra_bool}\n",
                "  print (res, g, b, useFamily {k2})\n",
            ),
            xs = xs,
            k1 = k1,
            k2 = k2,
            extra_bool = extra_bool,
        );

        ProgramSpec {
            category: "rw_multimod",
            files: vec![
                ("LibA.hs".into(), lib_a),
                ("LibB.hs".into(), lib_b),
                ("Main.hs".into(), main_hs),
            ],
            main_file: "Main.hs".into(),
            extra_flags: Vec::new(),
            run_args: Vec::new(),
        }
    } else {
        let main_hs = format!(
            concat!(
                "{{-# LANGUAGE BangPatterns, PatternSynonyms #-}}\n",
                "module Main where\n\n",
                "import Data.List (foldl')\n",
                "import LibA\n\n",
                "main :: IO ()\n",
                "main = do\n",
                "  let xs = {xs} :: [Int]\n",
                "      !a = foldl' stepAcc ZeroAcc xs\n",
                "      !b = foldl' stepAcc (mkAcc {k1} {k2}) (reverse xs)\n",
                "      !g = familyEval (TPair (TInt (measure a)) (TBool False))\n",
                "  print (unAcc a, unAcc b, foldMetric xs, combine a b, g)\n",
            ),
            xs = xs,
            k1 = k1,
            k2 = k2,
        );

        ProgramSpec {
            category: "rw_multimod",
            files: vec![("LibA.hs".into(), lib_a), ("Main.hs".into(), main_hs)],
            main_file: "Main.hs".into(),
            extra_flags: Vec::new(),
            run_args: Vec::new(),
        }
    }
}

fn gen_multimod_hs_boot(rng: &mut Rng) -> ProgramSpec {
    let k1 = rng.range_i64(2, 13);
    let k2 = rng.range_i64(3, 17);
    let depth = rng.range_i64(4, 10);

    let mut_a_boot = String::from(concat!(
        "module MutA where\n\n",
        "data NodeA\n",
        "evalA :: Int -> NodeA -> Int\n",
        "mkLeafA :: Int -> NodeA\n",
    ));

    let mut_b = format!(
        concat!(
            "{{-# LANGUAGE BangPatterns #-}}\n",
            "module MutB\n",
            "  ( NodeB(..)\n",
            "  , evalB\n",
            "  , makeWrapB\n",
            "  ) where\n\n",
            "import {{-# SOURCE #-}} MutA (NodeA, evalA, mkLeafA)\n\n",
            "data NodeB = LeafB !Int | WrapB !Int NodeA\n\n",
            "evalB :: Int -> NodeB -> Int\n",
            "evalB !d (LeafB x)   = x * {k1} + d\n",
            "evalB !d (WrapB x a)\n",
            "  | d <= 0    = x\n",
            "  | otherwise = x + evalA (d - 1) a\n\n",
            "makeWrapB :: Int -> NodeB\n",
            "makeWrapB n = WrapB n (mkLeafA (n + {k2}))\n",
        ),
        k1 = k1,
        k2 = k2,
    );

    let mut_a = format!(
        concat!(
            "{{-# LANGUAGE BangPatterns #-}}\n",
            "module MutA\n",
            "  ( NodeA(..)\n",
            "  , evalA\n",
            "  , mkLeafA\n",
            "  , buildTree\n",
            "  ) where\n\n",
            "import MutB (NodeB(..), evalB, makeWrapB)\n\n",
            "data NodeA = LeafA !Int | BranchA !Int NodeB\n\n",
            "mkLeafA :: Int -> NodeA\n",
            "mkLeafA = LeafA\n\n",
            "evalA :: Int -> NodeA -> Int\n",
            "evalA !d (LeafA x) = x * {k2} - d\n",
            "evalA !d (BranchA x b)\n",
            "  | d <= 0    = x\n",
            "  | otherwise = x * 2 + evalB (d - 1) b\n\n",
            "buildTree :: Int -> NodeA\n",
            "buildTree !n\n",
            "  | n <= 0    = LeafA {k1}\n",
            "  | even n    = BranchA n (WrapB (n + 1) (buildTree (n - 1)))\n",
            "  | otherwise = BranchA n (makeWrapB (n + {k2}))\n",
        ),
        k1 = k1,
        k2 = k2,
    );

    let main_hs = format!(
        concat!(
            "module Main where\n\n",
            "import MutA (NodeA(..), buildTree, evalA)\n",
            "import MutB (NodeB(..), evalB)\n\n",
            "main :: IO ()\n",
            "main = do\n",
            "  let t = buildTree {depth}\n",
            "      r1 = evalA {depth} t\n",
            "      r2 = evalB {depth} (WrapB {k1} t)\n",
            "      r3 = evalB {depth} (LeafB {k2})\n",
            "  print (r1, r2, r3)\n",
        ),
        depth = depth,
        k1 = k1,
        k2 = k2,
    );

    ProgramSpec {
        category: "rw_multimod",
        files: vec![
            ("MutA.hs-boot".into(), mut_a_boot),
            ("MutB.hs".into(), mut_b),
            ("MutA.hs".into(), mut_a),
            ("Main.hs".into(), main_hs),
        ],
        main_file: "Main.hs".into(),
        extra_flags: Vec::new(),
        run_args: Vec::new(),
    }
}

fn gen_multimod_rules_orphans(rng: &mut Rng) -> ProgramSpec {
    let k1 = rng.range_i64(2, 11);
    let k2 = rng.range_i64(-12, 12);
    let n = rng.range_usize(6, 12);
    let xs = gen_int_list(rng, n, -20, 20);

    let rules_base = format!(
        concat!(
            "{{-# LANGUAGE BangPatterns #-}}\n",
            "module RulesBase\n",
            "  ( Calc(..)\n",
            "  , doubleCalc\n",
            "  , stepF\n",
            "  , stepF2\n",
            "  ) where\n\n",
            "class Calc a where\n",
            "  calc :: a -> Int\n\n",
            "instance Calc Int where\n",
            "  calc x = x * {k1} + {k2}\n\n",
            "{{-# INLINABLE doubleCalc #-}}\n",
            "{{-# SPECIALIZE doubleCalc :: Int -> Int #-}}\n",
            "doubleCalc :: Calc a => a -> Int\n",
            "doubleCalc x = calc x * 2 + 1\n\n",
            "{{-# NOINLINE [1] stepF #-}}\n",
            "stepF :: Int -> Int\n",
            "stepF !x = x * {k1} + {k2}\n\n",
            "{{-# NOINLINE stepF2 #-}}\n",
            "stepF2 :: Int -> Int\n",
            "stepF2 !x = x * ({k1} * {k1}) + {k2} * ({k1} + 1)\n\n",
            "{{-# RULES \"stepF/stepF\" forall x. stepF (stepF x) = stepF2 x #-}}\n",
        ),
        k1 = lit_i64(k1),
        k2 = lit_i64(k2),
    );

    let rules_orphan = format!(
        concat!(
            "{{-# OPTIONS_GHC -Wno-orphans #-}}\n",
            "module RulesOrphan () where\n\n",
            "import RulesBase (Calc(..))\n\n",
            "instance Calc Bool where\n",
            "  calc True  = {k1}\n",
            "  calc False = {k2}\n\n",
            "instance (Calc a, Calc b) => Calc (a, b) where\n",
            "  calc (a, b) = calc a * 3 + calc b\n",
        ),
        k1 = lit_i64(k1),
        k2 = lit_i64(k2),
    );

    let main_hs = format!(
        concat!(
            "module Main where\n\n",
            "import RulesBase\n",
            "import RulesOrphan ()\n\n",
            "main :: IO ()\n",
            "main = do\n",
            "  let xs = {xs} :: [Int]\n",
            "      r1 = map doubleCalc xs\n",
            "      r2 = map (\\x -> stepF (stepF x)) xs\n",
            "      r3 = doubleCalc (True, {k1} :: Int)\n",
            "      r4 = calc (False, {k2} :: Int)\n",
            "  print (r1, r2, r3, r4)\n",
        ),
        xs = xs,
        k1 = lit_i64(k1),
        k2 = lit_i64(k2),
    );

    ProgramSpec {
        category: "rw_multimod",
        files: vec![
            ("RulesBase.hs".into(), rules_base),
            ("RulesOrphan.hs".into(), rules_orphan),
            ("Main.hs".into(), main_hs),
        ],
        main_file: "Main.hs".into(),
        extra_flags: Vec::new(),
        run_args: Vec::new(),
    }
}

fn gen_multimod_patsyns_families(rng: &mut Rng) -> ProgramSpec {
    let k1 = rng.range_i64(2, 13);
    let k2 = rng.range_i64(1, 20);
    let n = rng.range_usize(6, 12);
    let xs = gen_int_list(rng, n, -15, 15);

    let pat_lib = format!(
        concat!(
            "{{-# LANGUAGE BangPatterns, PatternSynonyms, TypeFamilies #-}}\n",
            "module PatLib\n",
            "  ( Sign\n",
            "  , mkSign\n",
            "  , pattern NegP\n",
            "  , pattern ZeroP\n",
            "  , pattern PosP\n",
            "  , Storage(..)\n",
            "  ) where\n\n",
            "data Sign = SNeg !Int | SZero | SPos !Int deriving (Eq, Show)\n\n",
            "mkSign :: Int -> Sign\n",
            "mkSign n\n",
            "  | n < 0     = SNeg (negate n)\n",
            "  | n == 0    = SZero\n",
            "  | otherwise = SPos n\n\n",
            "pattern NegP :: Int -> Sign\n",
            "pattern NegP n = SNeg n\n\n",
            "pattern ZeroP :: Sign\n",
            "pattern ZeroP = SZero\n\n",
            "pattern PosP :: Int -> Sign\n",
            "pattern PosP n = SPos n\n\n",
            "{{-# COMPLETE NegP, ZeroP, PosP :: Sign #-}}\n\n",
            "class Storage k where\n",
            "  type KeyOf k\n",
            "  data Bag k\n",
            "  emptyBag :: Bag k\n",
            "  pushBag  :: KeyOf k -> Bag k -> Bag k\n",
            "  sumBag   :: Bag k -> Int\n\n",
            "instance Storage Int where\n",
            "  type KeyOf Int = Int\n",
            "  data Bag Int = IntBag !Int !Int deriving Show\n",
            "  emptyBag = IntBag 0 0\n",
            "  pushBag !v (IntBag cnt tot) = IntBag (cnt + 1) (tot + v)\n",
            "  sumBag (IntBag cnt tot) = cnt * {k1} + tot\n",
        ),
        k1 = k1,
    );

    let main_hs = format!(
        concat!(
            "{{-# LANGUAGE PatternSynonyms #-}}\n",
            "module Main where\n\n",
            "import Data.List (foldl')\n",
            "import PatLib\n\n",
            "scoreSign :: Sign -> Int\n",
            "scoreSign (NegP n) = negate n * 2\n",
            "scoreSign ZeroP    = 100\n",
            "scoreSign (PosP n) = n * 3\n\n",
            "main :: IO ()\n",
            "main = do\n",
            "  let xs = {xs} :: [Int]\n",
            "      ss = ZeroP : PosP {k2} : map mkSign xs\n",
            "      tot = sum (map scoreSign ss)\n",
            "      bag = foldl' (\\b x -> pushBag x b) (emptyBag :: Bag Int) xs\n",
            "  print (tot, sumBag bag, bag)\n",
        ),
        xs = xs,
        k2 = k2,
    );

    ProgramSpec {
        category: "rw_multimod",
        files: vec![("PatLib.hs".into(), pat_lib), ("Main.hs".into(), main_hs)],
        main_file: "Main.hs".into(),
        extra_flags: Vec::new(),
        run_args: Vec::new(),
    }
}

// ---------------------------------------------------------------------------
// 2. Unboxed tuples/sums, STUArray, ByteArray#, sized Int/Word, FP loops
// ---------------------------------------------------------------------------

fn gen_unboxed_st(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 2) {
        // Variant A: STUArray in-place loops (-package array)
        0 => {
            let n = rng.range_i64(24, 96);
            let a_mul = rng.range_i64(3, 19);
            let b_add = rng.range_i64(1, 37);
            let mod_v = rng.range_i64(17, 97);
            let elem_kind = rng.range_usize(0, 3);
            let (ty_name, init_expr, step_expr, fold_expr) = match elem_kind {
                0 => (
                    "Int32",
                    format!("fromIntegral ((i * {a_mul} + {b_add}) `mod` {mod_v}) :: Int32"),
                    "fromIntegral (v + prev * 3 - fromIntegral i) :: Int32",
                    "foldl' (\\acc x -> acc * 31 + fromIntegral x) (0 :: Int64) (elems arr)",
                ),
                1 => (
                    "Word8",
                    format!("fromIntegral ((i * {a_mul} + {b_add}) .&. 255) :: Word8"),
                    "xor v (rotateL prev 3 + fromIntegral i) :: Word8",
                    "foldl' (\\acc x -> acc * 131 + fromIntegral x) (0 :: Int64) (elems arr)",
                ),
                2 => (
                    "Int64",
                    format!("fromIntegral (i * i * {a_mul} - i * {b_add}) :: Int64"),
                    "v + prev `quot` 2 + fromIntegral i",
                    "foldl' (\\acc x -> xor (acc * 17) x) (0 :: Int64) (elems arr)",
                ),
                _ => (
                    "Double",
                    format!("fromIntegral ((i * {a_mul} + {b_add}) `mod` {mod_v}) * 0.25 :: Double"),
                    "v * 0.5 + prev * 0.25 + 1.0",
                    "foldl' (\\acc x -> acc + (round (x * 1000) :: Int64)) (0 :: Int64) (elems arr)",
                ),
            };

            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns, FlexibleContexts #-}}\n",
                    "module Main where\n\n",
                    "import Control.Monad (forM_)\n",
                    "import Control.Monad.ST (ST)\n",
                    "import Data.Array.ST (STUArray, newArray, readArray, writeArray, runSTUArray)\n",
                    "import Data.Array.Unboxed (UArray, (!), elems)\n",
                    "import Data.Bits (xor, (.&.), rotateL)\n",
                    "import Data.Int (Int32, Int64)\n",
                    "import Data.List (foldl')\n",
                    "import Data.Word (Word8)\n\n",
                    "buildArr :: Int -> UArray Int {ty_name}\n",
                    "buildArr n = runSTUArray $ do\n",
                    "  a <- newArray (0, n - 1) 0 :: ST s (STUArray s Int {ty_name})\n",
                    "  forM_ [0 .. n - 1] $ \\ !i ->\n",
                    "    writeArray a i ({init_expr})\n",
                    "  forM_ [1 .. n - 1] $ \\ !i -> do\n",
                    "    prev <- readArray a (i - 1)\n",
                    "    v <- readArray a i\n",
                    "    writeArray a i ({step_expr})\n",
                    "  -- Reverse second half in-place\n",
                    "  let half = n `quot` 2\n",
                    "      go !l !r\n",
                    "        | l >= r = pure ()\n",
                    "        | otherwise = do\n",
                    "            vl <- readArray a l\n",
                    "            vr <- readArray a r\n",
                    "            writeArray a l vr\n",
                    "            writeArray a r vl\n",
                    "            go (l + 1) (r - 1)\n",
                    "  go half (n - 1)\n",
                    "  pure a\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let arr = buildArr {n}\n",
                    "      h = {fold_expr}\n",
                    "  print (h, arr ! 0, arr ! ({n} - 1))\n",
                ),
                ty_name = ty_name,
                init_expr = init_expr,
                step_expr = step_expr,
                n = n,
                fold_expr = fold_expr,
            );
            ProgramSpec {
                category: "rw_unboxed_st",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "array".into()],
                run_args: Vec::new(),
            }
        }
        // Variant B: Raw GHC.Exts UnboxedTuples (2..4), UnboxedSums (SumRet), MutableByteArray#
        1 => {
            let n = rng.range_i64(20, 80);
            let k1 = rng.range_i64(2, 11);
            let k2 = rng.range_i64(3, 17);
            let k3 = rng.range_i64(1, 7);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns, MagicHash, UnboxedTuples, UnboxedSums #-}}\n",
                    "module Main where\n\n",
                    "import GHC.Exts\n",
                    "import GHC.IO (IO(..))\n\n",
                    "{{-# NOINLINE step4 #-}}\n",
                    "step4 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int#, Int#, Int# #)\n",
                    "step4 a b c d =\n",
                    "  let !na = (a +# b) *# {k1}#\n",
                    "      !nb = xorI# b (c +# {k2}#)\n",
                    "      !nc = (c -# a) `remInt#` 997#\n",
                    "      !nd = (d +# 1#) +# andI# na 15#\n",
                    "  in (# na `remInt#` 100003#, nb `remInt#` 100003#, nc, nd #)\n\n",
                    "{{-# NOINLINE classify #-}}\n",
                    "classify :: Int# -> (# Int# | Word# | Double# #)\n",
                    "classify x =\n",
                    "  case x `remInt#` 3# of\n",
                    "    0# -> (# x *# {k1}# | | #)\n",
                    "    1# -> (# | int2Word# (x +# 100#) | #)\n",
                    "    _  -> (# | | int2Double# x *## 1.5## #)\n\n",
                    "loopUnboxed :: Int# -> Int# -> Int# -> Int# -> Int# -> (# Int#, Int#, Int#, Int# #)\n",
                    "loopUnboxed 0# a b c d = (# a, b, c, d #)\n",
                    "loopUnboxed n a b c d =\n",
                    "  let !(# a1, b1, c1, d1 #) = step4 a b c d\n",
                    "      !delta = case classify n of\n",
                    "        (# vi | | #) -> vi\n",
                    "        (# | vw | #) -> word2Int# (and# vw 255##)\n",
                    "        (# | | vd #) -> double2Int# vd\n",
                    "  in loopUnboxed (n -# 1#) (a1 +# delta) b1 c1 d1\n\n",
                    "rawByteArrayTest :: Int -> IO Int\n",
                    "rawByteArrayTest (I# len#) = IO $ \\s0 ->\n",
                    "  case newByteArray# (len# *# 8#) s0 of\n",
                    "    (# s1, mba #) ->\n",
                    "      let fill i s\n",
                    "            | isTrue# (i >=# len#) = s\n",
                    "            | otherwise =\n",
                    "                let !v = (i *# {k2}# +# {k3}#) `xorI#` uncheckedIShiftL# i 2#\n",
                    "                in case writeIntArray# mba i v s of\n",
                    "                     s' -> fill (i +# 1#) s'\n",
                    "          s2 = fill 0# s1\n",
                    "          accLoop i acc s\n",
                    "            | isTrue# (i >=# len#) = (# s, I# acc #)\n",
                    "            | otherwise =\n",
                    "                case readIntArray# mba i s of\n",
                    "                  (# s', v #) -> accLoop (i +# 1#) (acc +# v *# (i +# 1#)) s'\n",
                    "      in accLoop 0# 0# s2\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let !(# a, b, c, d #) = loopUnboxed {n}# {k1}# {k2}# {k3}# 0#\n",
                    "  baSum <- rawByteArrayTest {n}\n",
                    "  print (I# a, I# b, I# c, I# d, baSum)\n",
                ),
                k1 = k1,
                k2 = k2,
                k3 = k3,
                n = n,
            );
            ProgramSpec::single("rw_unboxed_st", src)
        }
        // Variant C: Sized Int8..64, Word8..64, Natural, two-limb Integer, Float/Double + invariant loop peeling
        _ => {
            let n = rng.range_i64(40, 140);
            let inv_a = rng.range_i64(3, 29);
            let inv_b = rng.range_i64(5, 31);
            let shift_k = rng.range_i64(1, 6);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import Data.Bits\n",
                    "import Data.Int\n",
                    "import Data.Word\n",
                    "import Numeric.Natural (Natural)\n\n",
                    "{{-# NOINLINE runSized #-}}\n",
                    "runSized :: Int -> Int -> Int -> (Int8, Int16, Int32, Int64, Word8, Word16, Word32, Word64)\n",
                    "runSized !limit !invA !invB = go 0 1 2 3 4 5 6 7 8\n",
                    "  where\n",
                    "    -- invA and invB are loop-invariant captured variables (tests LICM / peeling)\n",
                    "    go !i !a8 !a16 !a32 !a64 !w8 !w16 !w32 !w64\n",
                    "      | i >= limit = (a8, a16, a32, a64, w8, w16, w32, w64)\n",
                    "      | otherwise =\n",
                    "          let !na8  = a8 + fromIntegral (invA + i) - fromIntegral (popCount w8)\n",
                    "              !na16 = a16 * 3 + fromIntegral (invB - i) + fromIntegral (countLeadingZeros w16)\n",
                    "              !na32 = xor a32 (fromIntegral (i * invA + invB)) + fromIntegral (countTrailingZeros (w32 .|. 1))\n",
                    "              !na64 = a64 + fromIntegral na32 * fromIntegral invA\n",
                    "              !nw8  = rotateL (w8 + fromIntegral i) {shift_k}\n",
                    "              !nw16 = byteSwap16 (w16 + fromIntegral invB)\n",
                    "              !nw32 = byteSwap32 (xor w32 (fromIntegral i * 2654435761))\n",
                    "              !nw64 = byteSwap64 (w64 + fromIntegral nw32 + fromIntegral invA)\n",
                    "          in go (i + 1) na8 na16 na32 na64 nw8 nw16 nw32 nw64\n\n",
                    "bigNumTest :: Int -> (Integer, Natural, Int)\n",
                    "bigNumTest k =\n",
                    "  let !x = ((2 :: Integer) ^ (70 :: Int) + fromIntegral k * 1000000000000000003)\n",
                    "      !y = ((2 :: Integer) ^ (65 :: Int) + fromIntegral (k + 7) * 999999999989)\n",
                    "      !(q, r) = quotRem (x * 3 - y) (y `quot` 17 + 1)\n",
                    "      !na = ((2 :: Natural) ^ (66 :: Int) + fromIntegral (abs k + 1))\n",
                    "      !nb = ((2 :: Natural) ^ (33 :: Int) + fromIntegral (abs k + 9))\n",
                    "      !nc = (na * 5 + nb) `quot` (nb + 3)\n",
                    "      !f  = (fromIntegral k * 0.125 :: Float) + 3.5\n",
                    "      !d  = (fromIntegral k * 0.0625 :: Double) + realToFrac f\n",
                    "  in (q + r + gcd x y, nc, round ((d * d + sqrt (abs d + 1.0)) * 1000))\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  print (runSized {n} {inv_a} {inv_b})\n",
                    "  print (bigNumTest {inv_a})\n",
                ),
                shift_k = shift_k,
                n = n,
                inv_a = inv_a,
                inv_b = inv_b,
            );
            ProgramSpec::single("rw_unboxed_st", src)
        }
    }
}

// ---------------------------------------------------------------------------
// 3. Real-world Monad stacks, CPS parsers, mtl, and Exception handling
// ---------------------------------------------------------------------------

fn gen_monad_stack(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 2) {
        // Variant A: Custom Reader+State+Except newtype stack + randomized imperative interpreter
        0 => {
            let n_steps = rng.range_usize(8, 18);
            let mut stmts = Vec::with_capacity(n_steps);
            for _ in 0..n_steps {
                let s = match rng.range_usize(0, 5) {
                    0 => format!("SAdd {}", lit_i64(rng.range_i64(-15, 15))),
                    1 => format!("SMul {}", lit_i64(rng.range_i64(2, 5))),
                    2 => format!("SMod {}", lit_i64(rng.range_i64(3, 19))),
                    3 => format!(
                        "SGuard {} (SAdd {}) (SAdd {})",
                        lit_i64(rng.range_i64(-5, 10)),
                        lit_i64(rng.range_i64(1, 9)),
                        lit_i64(rng.range_i64(-9, -1)),
                    ),
                    4 => format!(
                        "STry (SDiv {}) (SAdd {})",
                        lit_i64(rng.range_i64(0, 4)),
                        lit_i64(rng.range_i64(1, 12)),
                    ),
                    _ => "SAskAdd".into(),
                };
                stmts.push(s);
            }
            let init_env = lit_i64(rng.range_i64(2, 15));
            let init_st = lit_i64(rng.range_i64(-10, 20));
            let prog = format!("[{}]", stmts.join(", "));
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "newtype App r s a = App {{ runApp :: r -> s -> Either String (a, s) }}\n\n",
                    "instance Functor (App r s) where\n",
                    "  {{-# INLINE fmap #-}}\n",
                    "  fmap f (App g) = App $ \\r s -> case g r s of\n",
                    "    Left e        -> Left e\n",
                    "    Right (a, s') -> Right (f a, s')\n\n",
                    "instance Applicative (App r s) where\n",
                    "  {{-# INLINE pure #-}}\n",
                    "  pure a = App $ \\_ s -> Right (a, s)\n",
                    "  {{-# INLINE (<*>) #-}}\n",
                    "  App ff <*> App fa = App $ \\r s -> case ff r s of\n",
                    "    Left e        -> Left e\n",
                    "    Right (f, s1) -> case fa r s1 of\n",
                    "      Left e        -> Left e\n",
                    "      Right (a, s2) -> Right (f a, s2)\n\n",
                    "instance Monad (App r s) where\n",
                    "  {{-# INLINE (>>=) #-}}\n",
                    "  App fa >>= k = App $ \\r s -> case fa r s of\n",
                    "    Left e        -> Left e\n",
                    "    Right (a, s1) -> runApp (k a) r s1\n\n",
                    "ask :: App r s r\n",
                    "ask = App $ \\r s -> Right (r, s)\n\n",
                    "get :: App r s s\n",
                    "get = App $ \\_ s -> Right (s, s)\n\n",
                    "put :: s -> App r s ()\n",
                    "put !s = App $ \\_ _ -> Right ((), s)\n\n",
                    "throwE :: String -> App r s a\n",
                    "throwE e = App $ \\_ _ -> Left e\n\n",
                    "catchE :: App r s a -> (String -> App r s a) -> App r s a\n",
                    "catchE (App f) h = App $ \\r s -> case f r s of\n",
                    "  Left e  -> runApp (h e) r s\n",
                    "  Right x -> Right x\n\n",
                    "data Stmt\n",
                    "  = SAdd Int\n",
                    "  | SMul Int\n",
                    "  | SMod Int\n",
                    "  | SDiv Int\n",
                    "  | SAskAdd\n",
                    "  | SGuard Int Stmt Stmt\n",
                    "  | STry Stmt Stmt\n",
                    "  deriving Show\n\n",
                    "exec :: Stmt -> App Int (Int, Int) Int\n",
                    "exec (SAdd n) = do {{ (v, c) <- get; let {{ !v' = v + n }}; put (v', c + 1); pure v' }}\n",
                    "exec (SMul n) = do {{ (v, c) <- get; let {{ !v' = (v * n) `rem` 100003 }}; put (v', c + 1); pure v' }}\n",
                    "exec (SMod n) = do {{ (v, c) <- get; let {{ !v' = v `rem` n }}; put (v', c + 1); pure v' }}\n",
                    "exec (SDiv 0) = throwE \"div0\"\n",
                    "exec (SDiv n) = do {{ (v, c) <- get; let {{ !v' = v `quot` n }}; put (v', c + 1); pure v' }}\n",
                    "exec SAskAdd  = do {{ r <- ask; (v, c) <- get; let {{ !v' = v + r }}; put (v', c + 1); pure v' }}\n",
                    "exec (SGuard t a b) = do\n",
                    "  (v, _) <- get\n",
                    "  if v >= t then exec a else exec b\n",
                    "exec (STry a h) = catchE (exec a) (\\_ -> exec h)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let prog = {prog}\n",
                    "  print (runApp (mapM exec prog) {init_env} ({init_st}, 0))\n",
                ),
                prog = prog,
                init_env = init_env,
                init_st = init_st,
            );
            ProgramSpec::single("rw_monad_stack", src)
        }
        // Variant B: Rank-N CPS recursive-descent parser (parsec-like) on randomized expressions
        1 => {
            let mut expr_s = String::new();
            let terms = rng.range_usize(4, 10);
            for i in 0..terms {
                if i > 0 {
                    let op = *rng.choose(&["+", "-", "*"]);
                    expr_s.push_str(op);
                }
                if rng.pct(35) {
                    let a = rng.range_i64(1, 25);
                    let b = rng.range_i64(1, 25);
                    let op = *rng.choose(&["+", "-", "*"]);
                    let _ = write!(expr_s, "({a}{op}{b})");
                } else {
                    let _ = write!(expr_s, "{}", rng.range_i64(0, 40));
                }
            }
            let src = format!(
                concat!(
                    "{{-# LANGUAGE RankNTypes, BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import Data.Char (isDigit, digitToInt)\n",
                    "import Data.List (foldl')\n\n",
                    "newtype Parser a = Parser\n",
                    "  {{ unP :: forall r. String -> (a -> String -> r) -> (String -> r) -> r }}\n\n",
                    "instance Functor Parser where\n",
                    "  fmap f (Parser p) = Parser $ \\s ok err -> p s (\\a s' -> ok (f a) s') err\n\n",
                    "instance Applicative Parser where\n",
                    "  pure a = Parser $ \\s ok _ -> ok a s\n",
                    "  Parser pf <*> Parser pa = Parser $ \\s ok err ->\n",
                    "    pf s (\\f s1 -> pa s1 (\\a s2 -> ok (f a) s2) err) err\n\n",
                    "instance Monad Parser where\n",
                    "  Parser pa >>= k = Parser $ \\s ok err ->\n",
                    "    pa s (\\a s1 -> unP (k a) s1 ok err) err\n\n",
                    "alt :: Parser a -> Parser a -> Parser a\n",
                    "alt (Parser p1) (Parser p2) = Parser $ \\s ok err -> p1 s ok (\\_ -> p2 s ok err)\n\n",
                    "satisfy :: (Char -> Bool) -> Parser Char\n",
                    "satisfy f = Parser $ \\s ok err -> case s of\n",
                    "  (c:cs) | f c -> ok c cs\n",
                    "  _            -> err \"unexpected\"\n\n",
                    "char :: Char -> Parser Char\n",
                    "char c = satisfy (== c)\n\n",
                    "manyP :: Parser a -> Parser [a]\n",
                    "manyP p = alt (do {{ x <- p; xs <- manyP p; pure (x:xs) }}) (pure [])\n\n",
                    "someP :: Parser a -> Parser [a]\n",
                    "someP p = do {{ x <- p; xs <- manyP p; pure (x:xs) }}\n\n",
                    "pNat :: Parser Int\n",
                    "pNat = foldl' (\\acc d -> acc * 10 + digitToInt d) 0 <$> someP (satisfy isDigit)\n\n",
                    "pAtom :: Parser Int\n",
                    "pAtom = alt (do {{ _ <- char '('; v <- pExpr; _ <- char ')'; pure v }}) pNat\n\n",
                    "pTerm :: Parser Int\n",
                    "pTerm = do\n",
                    "  x <- pAtom\n",
                    "  rest <- manyP (char '*' *> pAtom)\n",
                    "  pure (foldl' (*) x rest)\n\n",
                    "pExpr :: Parser Int\n",
                    "pExpr = do\n",
                    "  x <- pTerm\n",
                    "  rest <- manyP (alt (do {{ _ <- char '+'; t <- pTerm; pure (+ t) }})\n",
                    "                     (do {{ _ <- char '-'; t <- pTerm; pure (subtract t) }}))\n",
                    "  pure (foldl' (\\acc f -> f acc) x rest)\n\n",
                    "runParser :: Parser a -> String -> Either String (a, String)\n",
                    "runParser (Parser p) s = p s (\\a remS -> Right (a, remS)) Left\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  print (runParser pExpr \"{expr_s}\")\n",
                    "  print (runParser pExpr \"({expr_s})+7\")\n",
                ),
                expr_s = expr_s,
            );
            ProgramSpec::single("rw_monad_stack", src)
        }
        // Variant C: mtl (ReaderT + StateT + ExceptT) + custom IO Exception + bracket
        _ => {
            let n = rng.range_i64(5, 20);
            let k = rng.range_i64(2, 9);
            let bad = rng.range_i64(1, n);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE FlexibleContexts, BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import Control.Exception (Exception, bracket, catch, throwIO)\n",
                    "import Control.Monad (forM_)\n",
                    "import Control.Monad.Except (ExceptT, MonadError(..), runExceptT)\n",
                    "import Control.Monad.Reader (MonadReader(..), ReaderT, runReaderT)\n",
                    "import Control.Monad.State.Strict (MonadState(..), StateT, modify', runStateT)\n",
                    "import Data.IORef (newIORef, modifyIORef', readIORef)\n\n",
                    "data MyErr = MyErr Int deriving (Eq, Show)\n",
                    "instance Exception MyErr\n\n",
                    "type M a = ReaderT Int (ExceptT String (StateT (Int, [Int]) IO)) a\n\n",
                    "step :: (MonadReader Int m, MonadError String m, MonadState (Int, [Int]) m) => Int -> m ()\n",
                    "step i = do\n",
                    "  r <- ask\n",
                    "  whenBad i $ throwError (\"hit:\" ++ show i)\n",
                    "  modify' (\\(!acc, xs) -> (acc + i * r, (i + r) : xs))\n",
                    "  where\n",
                    "    whenBad x act = if x == {bad} then act else pure ()\n\n",
                    "work :: M Int\n",
                    "work = do\n",
                    "  forM_ [1 .. {n}] $ \\i ->\n",
                    "    catchError (step i) (\\_ -> modify' (\\(!acc, xs) -> (acc - 1, xs)))\n",
                    "  (acc, _) <- get\n",
                    "  pure acc\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  res <- runStateT (runExceptT (runReaderT work {k})) (0, [])\n",
                    "  logRef <- newIORef (0 :: Int)\n",
                    "  ev <- catch\n",
                    "    (bracket\n",
                    "      (modifyIORef' logRef (+ 10) >> pure (1 :: Int))\n",
                    "      (\\_ -> modifyIORef' logRef (+ 100))\n",
                    "      (\\_ -> throwIO (MyErr {k}) >> pure (0 :: Int)))\n",
                    "    (\\(MyErr c) -> pure (c * 3))\n",
                    "  lv <- readIORef logRef\n",
                    "  print (res, ev, lv)\n",
                ),
                bad = bad,
                n = n,
                k = k,
            );
            ProgramSpec {
                category: "rw_monad_stack",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "mtl".into()],
                run_args: Vec::new(),
            }
        }
    }
}

// ---------------------------------------------------------------------------
// 4. Executable GADTs, Existentials, TypeFamilies, RankNTypes, DerivingVia, Coercible
// ---------------------------------------------------------------------------

fn gen_gadt_expr(rng: &mut Rng, is_int: bool, depth: usize) -> String {
    if depth == 0 {
        if is_int {
            return format!("(EInt ({}))", rng.range_i64(-15, 15));
        } else {
            return format!("(EBool {})", if rng.pct(50) { "True" } else { "False" });
        }
    }
    if is_int {
        match rng.range_usize(0, 4) {
            0 => format!(
                "(EAdd {} {})",
                gen_gadt_expr(rng, true, depth - 1),
                gen_gadt_expr(rng, true, depth - 1)
            ),
            1 => format!(
                "(EMul {} {})",
                gen_gadt_expr(rng, true, depth - 1),
                gen_gadt_expr(rng, true, depth - 1)
            ),
            2 => format!(
                "(EIf {} {} {})",
                gen_gadt_expr(rng, false, depth - 1),
                gen_gadt_expr(rng, true, depth - 1),
                gen_gadt_expr(rng, true, depth - 1)
            ),
            3 => format!(
                "(EFst (EPair {} {}))",
                gen_gadt_expr(rng, true, depth - 1),
                gen_gadt_expr(rng, false, depth - 1)
            ),
            _ => format!(
                "(ESnd (EPair {} {}))",
                gen_gadt_expr(rng, false, depth - 1),
                gen_gadt_expr(rng, true, depth - 1)
            ),
        }
    } else {
        match rng.range_usize(0, 3) {
            0 => format!(
                "(EEq {} {})",
                gen_gadt_expr(rng, true, depth - 1),
                gen_gadt_expr(rng, true, depth - 1)
            ),
            1 => format!(
                "(ELt {} {})",
                gen_gadt_expr(rng, true, depth - 1),
                gen_gadt_expr(rng, true, depth - 1)
            ),
            2 => format!("(ENot {})", gen_gadt_expr(rng, false, depth - 1)),
            _ => format!(
                "(EIf {} {} {})",
                gen_gadt_expr(rng, false, depth - 1),
                gen_gadt_expr(rng, false, depth - 1),
                gen_gadt_expr(rng, false, depth - 1)
            ),
        }
    }
}

fn gen_gadt_poly(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 2) {
        // Variant A: Typed GADT evaluator + existentials + Typeable dynamic cast
        0 => {
            let e1 = gen_gadt_expr(rng, true, 3);
            let e2 = gen_gadt_expr(rng, true, 3);
            let b1 = gen_gadt_expr(rng, false, 3);
            let k = rng.range_i64(1, 20);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE GADTs, ExistentialQuantification, ScopedTypeVariables #-}}\n",
                    "module Main where\n\n",
                    "import Data.Maybe (mapMaybe)\n",
                    "import Data.Typeable (Typeable, cast)\n\n",
                    "data Expr a where\n",
                    "  EInt  :: Int -> Expr Int\n",
                    "  EBool :: Bool -> Expr Bool\n",
                    "  EAdd  :: Expr Int -> Expr Int -> Expr Int\n",
                    "  EMul  :: Expr Int -> Expr Int -> Expr Int\n",
                    "  EEq   :: Expr Int -> Expr Int -> Expr Bool\n",
                    "  ELt   :: Expr Int -> Expr Int -> Expr Bool\n",
                    "  ENot  :: Expr Bool -> Expr Bool\n",
                    "  EPair :: Expr a -> Expr b -> Expr (a, b)\n",
                    "  EFst  :: Expr (a, b) -> Expr a\n",
                    "  ESnd  :: Expr (a, b) -> Expr b\n",
                    "  EIf   :: Expr Bool -> Expr a -> Expr a -> Expr a\n\n",
                    "eval :: Expr a -> a\n",
                    "eval (EInt n)    = n\n",
                    "eval (EBool b)   = b\n",
                    "eval (EAdd x y)  = eval x + eval y\n",
                    "eval (EMul x y)  = (eval x * eval y) `rem` 100003\n",
                    "eval (EEq x y)   = eval x == eval y\n",
                    "eval (ELt x y)   = eval x < eval y\n",
                    "eval (ENot x)    = not (eval x)\n",
                    "eval (EPair x y) = (eval x, eval y)\n",
                    "eval (EFst p)    = fst (eval p)\n",
                    "eval (ESnd p)    = snd (eval p)\n",
                    "eval (EIf c t f) = if eval c then eval t else eval f\n\n",
                    "data Dyn = forall a. (Show a, Typeable a) => Dyn a\n\n",
                    "showDyn :: Dyn -> String\n",
                    "showDyn (Dyn x) = show x\n\n",
                    "asInt :: Dyn -> Maybe Int\n",
                    "asInt (Dyn x) = cast x\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let v1 = eval {e1}\n",
                    "      v2 = eval {e2}\n",
                    "      vb = eval {b1}\n",
                    "      bag = [Dyn v1, Dyn vb, Dyn (v2 + {k}), Dyn \"ok\", Dyn (v1, vb)]\n",
                    "  print (v1, v2, vb, map showDyn bag, sum (mapMaybe asInt bag))\n",
                ),
                e1 = e1,
                e2 = e2,
                b1 = b1,
                k = k,
            );
            ProgramSpec::single("rw_gadt_poly", src)
        }
        // Variant B: DerivingVia, GND, Coercible, TypeFamilies, Associated Data Families
        1 => {
            let n = rng.range_usize(6, 12);
            let xs = gen_int_list(rng, n, -20, 20);
            let k = rng.range_i64(2, 11);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE DerivingVia, GeneralizedNewtypeDeriving, TypeFamilies, ScopedTypeVariables #-}}\n",
                    "module Main where\n\n",
                    "import Data.Coerce (coerce)\n",
                    "import Data.Monoid (Sum(..), Product(..))\n\n",
                    "newtype Score = Score Int\n",
                    "  deriving (Eq, Ord, Show, Num)\n",
                    "  deriving (Semigroup, Monoid) via (Sum Int)\n\n",
                    "newtype Factor = Factor Int\n",
                    "  deriving (Eq, Ord, Show, Num)\n",
                    "  deriving (Semigroup, Monoid) via (Product Int)\n\n",
                    "class Container c where\n",
                    "  type Elem c\n",
                    "  data Snapshot c\n",
                    "  snap :: c -> Snapshot c\n",
                    "  total :: Snapshot c -> Int\n\n",
                    "instance Container [Int] where\n",
                    "  type Elem [Int] = Int\n",
                    "  data Snapshot [Int] = ListSnap !Int !Int deriving Show\n",
                    "  snap xs = ListSnap (length xs) (sum xs)\n",
                    "  total (ListSnap n s) = n * {k} + s\n\n",
                    "type family Flip a where\n",
                    "  Flip (a, b) = (b, a)\n",
                    "  Flip a      = a\n\n",
                    "swapT :: (Int, Bool) -> Flip (Int, Bool)\n",
                    "swapT (a, b) = (b, a)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let ns = {xs} :: [Int]\n",
                    "      scores :: [Score]\n",
                    "      scores = coerce ns\n",
                    "      totScore = mconcat scores\n",
                    "      facs :: [Factor]\n",
                    "      facs = coerce (map (\\x -> (abs x `mod` 3) + 1) ns)\n",
                    "      totFac = mconcat facs\n",
                    "      s = snap ns\n",
                    "  print (totScore, totFac, total s, swapT (coerce totScore, True))\n",
                ),
                k = k,
                xs = xs,
            );
            ProgramSpec::single("rw_gadt_poly", src)
        }
        // Variant C: RankNTypes Church lists, DeriveFunctor/Foldable/Traversable, apply_3..5
        _ => {
            let n = rng.range_usize(6, 14);
            let xs = gen_int_list(rng, n, -15, 15);
            let k1 = rng.range_i64(2, 9);
            let k2 = rng.range_i64(1, 7);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE RankNTypes, DeriveFunctor, DeriveFoldable, DeriveTraversable, BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import Data.Foldable (toList)\n\n",
                    "newtype CList a = CList {{ foldC :: forall r. (a -> r -> r) -> r -> r }}\n\n",
                    "fromL :: [a] -> CList a\n",
                    "fromL xs = CList $ \\c n -> foldr c n xs\n\n",
                    "mapC :: (a -> b) -> CList a -> CList b\n",
                    "mapC f (CList g) = CList $ \\c n -> g (c . f) n\n\n",
                    "filterC :: (a -> Bool) -> CList a -> CList a\n",
                    "filterC p (CList g) = CList $ \\c n -> g (\\x acc -> if p x then c x acc else acc) n\n\n",
                    "appendC :: CList a -> CList a -> CList a\n",
                    "appendC (CList a) (CList b) = CList $ \\c n -> a c (b c n)\n\n",
                    "toL :: CList a -> [a]\n",
                    "toL (CList g) = g (:) []\n\n",
                    "data Rose a = Rose a [Rose a] deriving (Eq, Show, Functor, Foldable, Traversable)\n\n",
                    "{{-# NOINLINE combine5 #-}}\n",
                    "combine5 :: Int -> Int -> Int -> Int -> Int -> Int\n",
                    "combine5 a b c d e = a * {k1} + b * 3 - c * {k2} + d - e\n\n",
                    "{{-# NOINLINE applyHo #-}}\n",
                    "applyHo :: (Int -> Int -> Int -> Int -> Int -> Int) -> Int -> Int\n",
                    "applyHo f x = f x (x + 1) (x + 2) (x + 3) (x + 4)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let ns = {xs} :: [Int]\n",
                    "      cl = appendC (mapC (* {k1}) (fromL ns)) (filterC (> 0) (fromL ns))\n",
                    "      t  = Rose {k1} [Rose x [Rose (x + 1) []] | x <- take 4 ns]\n",
                    "      t' = fmap (+ {k2}) t\n",
                    "      trav = traverse (\\x -> if x > -50 then Just (x * 2) else Nothing) t'\n",
                    "  print (toL cl, sum t', toList <$> trav, applyHo combine5 {k2})\n",
                ),
                k1 = k1,
                k2 = k2,
                xs = xs,
            );
            ProgramSpec::single("rw_gadt_poly", src)
        }
    }
}

// ---------------------------------------------------------------------------
// 5. GC & Allocation Stress, 10-constructor ADTs (>7 tag boundary), Lazy Streams
// ---------------------------------------------------------------------------

fn gen_gc_data(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 2) {
        // Variant A: Persistent BST with 1500..4000 inserts/deletes/lookups (nursery GC & tenuring)
        0 => {
            let n = rng.range_i64(1500, 4000);
            let seed_a = rng.range_i64(110351, 999983);
            let seed_c = rng.range_i64(12345, 54321);
            let mod_k = rng.range_i64(251, 997);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import Data.List (foldl')\n\n",
                    "data Tree = Empty | Node !Int !Int Tree Tree\n\n",
                    "insertT :: Int -> Int -> Tree -> Tree\n",
                    "insertT !k !v Empty = Node k v Empty Empty\n",
                    "insertT !k !v (Node k' v' l r)\n",
                    "  | k < k'    = Node k' v' (insertT k v l) r\n",
                    "  | k > k'    = Node k' v' l (insertT k v r)\n",
                    "  | otherwise = Node k (v' + v) l r\n\n",
                    "lookupT :: Int -> Tree -> Int\n",
                    "lookupT !_ Empty = 0\n",
                    "lookupT !k (Node k' v' l r)\n",
                    "  | k < k'    = lookupT k l\n",
                    "  | k > k'    = lookupT k r\n",
                    "  | otherwise = v'\n\n",
                    "deleteMin :: Tree -> Maybe (Int, Int, Tree)\n",
                    "deleteMin Empty = Nothing\n",
                    "deleteMin (Node k v Empty r) = Just (k, v, r)\n",
                    "deleteMin (Node k v l r) = case deleteMin l of\n",
                    "  Nothing         -> Just (k, v, r)\n",
                    "  Just (mk, mv, l') -> Just (mk, mv, Node k v l' r)\n\n",
                    "deleteT :: Int -> Tree -> Tree\n",
                    "deleteT !_ Empty = Empty\n",
                    "deleteT !k (Node k' v' l r)\n",
                    "  | k < k'    = Node k' v' (deleteT k l) r\n",
                    "  | k > k'    = Node k' v' l (deleteT k r)\n",
                    "  | otherwise = case deleteMin r of\n",
                    "      Nothing           -> l\n",
                    "      Just (mk, mv, r') -> Node mk mv l r'\n\n",
                    "foldT :: (Int -> Int -> Int -> Int) -> Int -> Tree -> Int\n",
                    "foldT _ !acc Empty = acc\n",
                    "foldT f !acc (Node k v l r) =\n",
                    "  let !a1 = foldT f acc l\n",
                    "      !a2 = f a1 k v\n",
                    "  in foldT f a2 r\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let keys = take {n} $ map (`mod` {mod_k}) $ iterate (\\x -> (x * {seed_a} + {seed_c}) `mod` 1048573) 17\n",
                    "      !t1 = foldl' (\\t (i, k) -> insertT k (i `mod` 13 + 1) t) Empty (zip [1 :: Int ..] keys)\n",
                    "      !t2 = foldl' (\\t k -> deleteT k t) t1 (take ({n} `quot` 4) keys)\n",
                    "      !chk = foldT (\\acc k v -> (acc * 31 + k * 7 + v) `rem` 1000000007) 0 t2\n",
                    "      !lks = sum [lookupT k t2 | k <- take 200 keys]\n",
                    "  print (chk, lks)\n",
                ),
                n = n,
                mod_k = mod_k,
                seed_a = seed_a,
                seed_c = seed_c,
            );
            ProgramSpec::single("rw_gc_data", src)
        }
        // Variant B: 10-constructor bytecode VM ADT (>7 pointer-tag boundary + jump table + mutual letrec)
        1 => {
            let n_ops = rng.range_usize(25, 60);
            let mut ops = Vec::with_capacity(n_ops);
            for _ in 0..n_ops {
                let op = match rng.range_usize(0, 9) {
                    0 => format!("OPush {}", lit_i64(rng.range_i64(-20, 20))),
                    1 => "OAdd".into(),
                    2 => "OSub".into(),
                    3 => "OMul".into(),
                    4 => "ODup".into(),
                    5 => "OSwap".into(),
                    6 => "ONeg".into(),
                    7 => format!("OClamp {}", rng.range_i64(5, 50)),
                    8 => "ORot".into(),
                    _ => "OXor".into(),
                };
                ops.push(op);
            }
            let ops_str = format!("[{}]", ops.join(", "));
            let mutual_n = rng.range_i64(30, 80);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import Data.Bits (xor)\n",
                    "import Data.List (foldl')\n\n",
                    "-- 10 constructors: crosses 3-bit pointer-tagging limit (7) & hits ADT jump tables\n",
                    "data Op\n",
                    "  = OPush !Int\n",
                    "  | OAdd\n",
                    "  | OSub\n",
                    "  | OMul\n",
                    "  | ODup\n",
                    "  | OSwap\n",
                    "  | ONeg\n",
                    "  | OClamp !Int\n",
                    "  | ORot\n",
                    "  | OXor\n",
                    "  deriving Show\n\n",
                    "step :: [Int] -> Op -> [Int]\n",
                    "step st op = case op of\n",
                    "  OPush n  -> n : st\n",
                    "  OAdd     -> case st of {{ (a:b:r) -> (b + a) : r; _ -> st }}\n",
                    "  OSub     -> case st of {{ (a:b:r) -> (b - a) : r; _ -> st }}\n",
                    "  OMul     -> case st of {{ (a:b:r) -> ((b * a) `rem` 100003) : r; _ -> st }}\n",
                    "  ODup     -> case st of {{ (a:r) -> a : a : r; _ -> 0 : st }}\n",
                    "  OSwap    -> case st of {{ (a:b:r) -> b : a : r; _ -> st }}\n",
                    "  ONeg     -> case st of {{ (a:r) -> (-a) : r; _ -> st }}\n",
                    "  OClamp m -> case st of {{ (a:r) -> max (-m) (min m a) : r; _ -> st }}\n",
                    "  ORot     -> case st of {{ (a:b:c:r) -> b : c : a : r; _ -> st }}\n",
                    "  OXor     -> case st of {{ (a:b:r) -> xor a b : r; _ -> st }}\n\n",
                    "-- Local mutual letrec test\n",
                    "mutualRun :: Int -> Int\n",
                    "mutualRun start =\n",
                    "  let goA !n !acc\n",
                    "        | n <= 0    = acc\n",
                    "        | even n    = goB (n - 1) (acc + n * 2)\n",
                    "        | otherwise = goC (n - 1) (acc - n)\n",
                    "      goB !n !acc\n",
                    "        | n <= 0    = acc + 1\n",
                    "        | otherwise = goA (n - 1) (acc + n + 3)\n",
                    "      goC !n !acc\n",
                    "        | n <= 0    = acc - 1\n",
                    "        | otherwise = goB (n - 1) (xor acc n)\n",
                    "  in goA start 0\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let prog = {ops_str}\n",
                    "      st1 = foldl' step [1, 2, 3] prog\n",
                    "      st2 = foldl' step st1 (reverse prog)\n",
                    "  print (take 10 st2, sum st2, mutualRun {mutual_n})\n",
                ),
                ops_str = ops_str,
                mutual_n = mutual_n,
            );
            ProgramSpec::single("rw_gc_data", src)
        }
        // Variant C: Lazy infinite streams, knot-tying, THUNK_ONCE, and IORef memoization
        _ => {
            let n_ham = rng.range_i64(40, 120);
            let n_fib = rng.range_i64(25, 45);
            let k = rng.range_i64(2, 9);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import Data.IORef (newIORef, readIORef, writeIORef)\n",
                    "import Data.List (foldl', unfoldr)\n\n",
                    "merge :: Ord a => [a] -> [a] -> [a]\n",
                    "merge xs@(x:xt) ys@(y:yt)\n",
                    "  | x < y     = x : merge xt ys\n",
                    "  | x > y     = y : merge xs yt\n",
                    "  | otherwise = x : merge xt yt\n",
                    "merge [] ys = ys\n",
                    "merge xs [] = xs\n\n",
                    "-- Knot-tied lazy Hamming stream & Fibonacci stream\n",
                    "hamming :: [Integer]\n",
                    "hamming = 1 : merge (map (*2) hamming) (merge (map (*3) hamming) (map (*5) hamming))\n\n",
                    "fibs :: [Integer]\n",
                    "fibs = 0 : 1 : zipWith (+) fibs (tail fibs)\n\n",
                    "collatzLen :: Int -> Int\n",
                    "collatzLen start = length $ unfoldr go start\n",
                    "  where\n",
                    "    go n\n",
                    "      | n <= 1    = Nothing\n",
                    "      | even n    = Just (n, n `quot` 2)\n",
                    "      | otherwise = Just (n, 3 * n + 1)\n\n",
                    "memoTest :: Int -> IO Int\n",
                    "memoTest limit = do\n",
                    "  cache <- newIORef ([] :: [(Int, Int)])\n",
                    "  let f n\n",
                    "        | n <= 1 = pure 1\n",
                    "        | otherwise = do\n",
                    "            m <- readIORef cache\n",
                    "            case lookup n m of\n",
                    "              Just v  -> pure v\n",
                    "              Nothing -> do\n",
                    "                a <- f (n - 1)\n",
                    "                b <- f (n - 2)\n",
                    "                let !v = (a + b + {k}) `rem` 1000003\n",
                    "                m' <- readIORef cache\n",
                    "                writeIORef cache ((n, v) : m')\n",
                    "                pure v\n",
                    "  f limit\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let h = hamming !! {n_ham}\n",
                    "      f = fibs !! {n_fib}\n",
                    "      c = foldl' (+) 0 [collatzLen i | i <- [1 .. 80]]\n",
                    "  mv <- memoTest 30\n",
                    "  print (h, f, c, mv)\n",
                ),
                k = k,
                n_ham = n_ham,
                n_fib = n_fib,
            );
            ProgramSpec::single("rw_gc_data", src)
        }
    }
}

// ---------------------------------------------------------------------------
// 6. Deterministic concurrency (forkIO, MVar, STM, -threaded + -N2)
// ---------------------------------------------------------------------------

fn gen_concurrency(rng: &mut Rng) -> ProgramSpec {
    let use_threaded = rng.pct(50);
    let n_workers = rng.range_i64(2, 5);
    let work_size = rng.range_i64(300, 1200);
    let k = rng.range_i64(3, 19);

    let mut extra_flags = Vec::new();
    let mut run_args = Vec::new();
    if use_threaded {
        extra_flags.push("-threaded".into());
        run_args.extend(["+RTS".into(), "-N2".into(), "-RTS".into()]);
    }

    if rng.pct(50) {
        // Variant A: forkIO + MVar parallel pure workers + bracket/mask
        let src = format!(
            concat!(
                "{{-# LANGUAGE BangPatterns #-}}\n",
                "module Main where\n\n",
                "import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)\n",
                "import Control.Exception (bracket, mask_)\n",
                "import Data.List (foldl')\n\n",
                "{{-# NOINLINE computeChunk #-}}\n",
                "computeChunk :: Int -> Int -> Int\n",
                "computeChunk !wid !n =\n",
                "  foldl' (\\acc i -> (acc * 31 + i * {k} + wid) `rem` 1000000007) wid [1 .. n]\n\n",
                "main :: IO ()\n",
                "main = do\n",
                "  mvs <- mapM (\\_ -> newEmptyMVar) [1 .. {n_workers} :: Int]\n",
                "  mapM_ (\\(wid, mv) -> forkIO $ mask_ $ do\n",
                "    let !r = computeChunk wid {work_size}\n",
                "    putMVar mv r) (zip [1 ..] mvs)\n",
                "  vals <- mapM takeMVar mvs\n",
                "  b <- bracket (pure (10 :: Int)) (\\_ -> pure ()) (\\x -> pure (x + sum vals))\n",
                "  print (vals, b)\n",
            ),
            k = k,
            n_workers = n_workers,
            work_size = work_size,
        );
        ProgramSpec {
            category: "rw_concurrency",
            files: vec![("Main.hs".into(), src)],
            main_file: "Main.hs".into(),
            extra_flags,
            run_args,
        }
    } else {
        // Variant B: STM TVars + retry + orElse + conservation invariant across forkIO workers
        extra_flags.extend(["-package".into(), "stm".into()]);
        let iters = rng.range_i64(20, 60);
        let init_bal = rng.range_i64(500, 2000);
        let src = format!(
            concat!(
                "{{-# LANGUAGE BangPatterns #-}}\n",
                "module Main where\n\n",
                "import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)\n",
                "import Control.Concurrent.STM\n",
                "import Control.Monad (replicateM_)\n\n",
                "transfer :: TVar Int -> TVar Int -> Int -> STM ()\n",
                "transfer from to amt = do\n",
                "  a <- readTVar from\n",
                "  check (a >= amt)\n",
                "  writeTVar from (a - amt)\n",
                "  modifyTVar' to (+ amt)\n\n",
                "main :: IO ()\n",
                "main = do\n",
                "  tA <- newTVarIO ({init_bal} :: Int)\n",
                "  tB <- newTVarIO ({init_bal} :: Int)\n",
                "  tDone <- newTVarIO (0 :: Int)\n",
                "  dones <- mapM (\\_ -> newEmptyMVar) [1 .. {n_workers} :: Int]\n",
                "  mapM_ (\\(wid, mv) -> forkIO $ do\n",
                "    replicateM_ {iters} $ atomically $ do\n",
                "      let amt = (wid * {k}) `mod` 13 + 1\n",
                "      if even wid\n",
                "        then transfer tA tB amt `orElse` transfer tB tA amt\n",
                "        else transfer tB tA amt `orElse` transfer tA tB amt\n",
                "      modifyTVar' tDone (+ 1)\n",
                "    putMVar mv ()) (zip [1 ..] dones)\n",
                "  mapM_ takeMVar dones\n",
                "  (a, b, totOps) <- atomically $ do\n",
                "    x <- readTVar tA\n",
                "    y <- readTVar tB\n",
                "    n <- readTVar tDone\n",
                "    pure (x, y, n)\n",
                "  -- Conservation invariant is 100% deterministic regardless of thread interleaving\n",
                "  print (a + b, totOps, a >= 0 && b >= 0)\n",
            ),
            init_bal = init_bal,
            n_workers = n_workers,
            iters = iters,
            k = k,
        );
        ProgramSpec {
            category: "rw_concurrency",
            files: vec![("Main.hs".into(), src)],
            main_file: "Main.hs".into(),
            extra_flags,
            run_args,
        }
    }
}

// ---------------------------------------------------------------------------
// 7. Boot library pipelines (containers, bytestring, text, parsec, binary,
//    lazy bytestring/builder, lazy text/utf8, array, mtl/transformers,
//    deepseq, pretty, filepath/time, advanced stm)
// ---------------------------------------------------------------------------

fn gen_boot_pkgs(rng: &mut Rng) -> ProgramSpec {
    match rng.range_usize(0, 12) {
        0 => {
            let n = rng.range_usize(10, 22);
            let xs = gen_int_list(rng, n, -20, 20);
            let k = rng.range_i64(2, 11);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import qualified Data.Map.Strict as M\n",
                    "import qualified Data.IntMap.Strict as IM\n",
                    "import qualified Data.Set as S\n",
                    "import qualified Data.Sequence as Seq\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let ns = {xs} :: [Int]\n",
                    "      m  = M.fromListWith (+) [(x `mod` 11, x * {k}) | x <- ns]\n",
                    "      im = IM.fromListWith (+) (zip [1..] ns)\n",
                    "      s  = S.fromList ns\n",
                    "      sq = Seq.fromList ns Seq.>< Seq.fromList (reverse ns)\n",
                    "  print (M.toAscList m, IM.size im, S.toAscList s, Seq.length sq)\n",
                ),
                xs = xs,
                k = k,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "containers".into()],
                run_args: Vec::new(),
            }
        }
        1 => {
            let n = rng.range_usize(12, 28);
            let bs = gen_int_list(rng, n, 32, 122);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import qualified Data.ByteString as BS\n",
                    "import Data.Word (Word8)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let raw = BS.pack (map fromIntegral ({bs} :: [Int]) :: [Word8])\n",
                    "      rev = BS.reverse raw\n",
                    "      flt = BS.filter (> 60) (BS.append raw rev)\n",
                    "      chk = BS.foldl' (\\acc w -> acc * 31 + fromIntegral w) (0 :: Int) flt\n",
                    "  print (BS.length flt, chk)\n",
                ),
                bs = bs,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "bytestring".into()],
                run_args: Vec::new(),
            }
        }
        2 => {
            let n = rng.range_i64(3, 9);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import qualified Data.Text as T\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let ts = [T.pack (\"tok_\" ++ show i) | i <- [1 .. {n} :: Int]]\n",
                    "      joined = T.intercalate (T.pack \",\") ts\n",
                    "      up = T.toUpper (T.reverse joined)\n",
                    "  print (T.length up, length (T.splitOn (T.pack \",\") up), T.take 16 up)\n",
                ),
                n = n,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "text".into()],
                run_args: Vec::new(),
            }
        }
        3 => {
            let items: Vec<String> = (0..rng.range_usize(4, 10))
                .map(|i| format!("k{i}={}", rng.range_i64(1, 99)))
                .collect();
            let input = items.join(";");
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import Text.Parsec\n",
                    "import Text.Parsec.String (Parser)\n\n",
                    "kv :: Parser (String, Int)\n",
                    "kv = do\n",
                    "  k <- many1 alphaNum\n",
                    "  _ <- char '='\n",
                    "  v <- read <$> many1 digit\n",
                    "  pure (k, v)\n\n",
                    "main :: IO ()\n",
                    "main = print (parse (kv `sepBy` char ';') \"\" \"{input}\")\n",
                ),
                input = input,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "parsec".into()],
                run_args: Vec::new(),
            }
        }
        // Variant 4: binary (Data.Binary, Put, Get, Generic Binary round-trip, Word16be/Word32le/Word64be)
        4 => {
            let k1 = rng.range_i64(1, 200);
            let k2 = rng.range_i64(-100, 100);
            let flag = if rng.pct(50) { "True" } else { "False" };
            let src = format!(
                concat!(
                    "{{-# LANGUAGE DeriveGeneric #-}}\n",
                    "module Main where\n\n",
                    "import Data.Binary (Binary(..), decode, encode)\n",
                    "import Data.Binary.Get (getWord16be, getWord32le, getWord64be, runGet)\n",
                    "import Data.Binary.Put (putWord16be, putWord32le, putWord64be, runPut)\n",
                    "import qualified Data.ByteString.Lazy as BL\n",
                    "import Data.Word (Word16, Word32, Word64)\n",
                    "import GHC.Generics (Generic)\n\n",
                    "data Item = ILeaf Int | INode String [Item] deriving (Eq, Show, Generic)\n",
                    "instance Binary Item\n\n",
                    "data Packet = Packet\n",
                    "  {{ pktId   :: Word32\n",
                    "  , pktFlag :: Bool\n",
                    "  , pktItem :: Item\n",
                    "  }} deriving (Eq, Show, Generic)\n",
                    "instance Binary Packet\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let pkt = Packet (fromIntegral ({k1} * 1009)) {flag} (INode \"root\" [ILeaf {k1}, ILeaf {k2}])\n",
                    "      enc = encode pkt\n",
                    "      dec = decode enc :: Packet\n",
                    "      raw = runPut $ do\n",
                    "        putWord16be (fromIntegral ({k1} * 257) :: Word16)\n",
                    "        putWord32le (fromIntegral ({k1} * 65537) :: Word32)\n",
                    "        putWord64be (fromIntegral ({k1} * 1000000007) :: Word64)\n",
                    "      unpacked = runGet ((,,) <$> getWord16be <*> getWord32le <*> getWord64be) raw\n",
                    "  print (dec == pkt, BL.length enc, BL.length raw, unpacked)\n",
                ),
                k1 = lit_i64(k1),
                k2 = lit_i64(k2),
                flag = flag,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec![
                    "-package".into(),
                    "binary".into(),
                    "-package".into(),
                    "bytestring".into(),
                ],
                run_args: Vec::new(),
            }
        }
        // Variant 5: lazy Data.ByteString.Lazy + Data.ByteString.Builder
        5 => {
            let n = rng.range_i64(4, 12);
            let k = rng.range_i64(10, 999);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import qualified Data.ByteString as BS\n",
                    "import qualified Data.ByteString.Builder as B\n",
                    "import qualified Data.ByteString.Lazy as BL\n",
                    "import Data.Word (Word32)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let hdr = BS.pack [65, 66, 67, 58]\n",
                    "      bld = mconcat\n",
                    "        [ B.byteString hdr\n",
                    "          <> B.intDec (i * {k})\n",
                    "          <> B.charUtf8 '/'\n",
                    "          <> B.word32HexFixed (fromIntegral (i * {k} * 2654435761) :: Word32)\n",
                    "          <> B.charUtf8 '\\x03bb'\n",
                    "          <> B.charUtf8 ';'\n",
                    "        | i <- [1 .. {n} :: Int]\n",
                    "        ]\n",
                    "      lbs = B.toLazyByteString bld\n",
                    "      chk = BL.foldl' (\\acc w -> acc * 31 + fromIntegral w) (0 :: Int) lbs\n",
                    "  print (BL.length lbs, BS.length (BL.toStrict lbs), chk)\n",
                ),
                k = k,
                n = n,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "bytestring".into()],
                run_args: Vec::new(),
            }
        }
        // Variant 6: lazy Data.Text.Lazy + Data.Text.Encoding with ASCII & multi-byte UTF-8
        6 => {
            let n = rng.range_i64(3, 8);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import qualified Data.ByteString as BS\n",
                    "import Data.Either (isLeft)\n",
                    "import qualified Data.Text as T\n",
                    "import qualified Data.Text.Encoding as TE\n",
                    "import qualified Data.Text.Lazy as TL\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let base = T.pack \"caf\\x00e9-\\x03bb-\\x2603\"\n",
                    "      parts = [TL.fromStrict (T.append base (T.pack (show i))) | i <- [1 .. {n} :: Int]]\n",
                    "      ltxt = TL.intercalate (TL.pack \"|\") parts\n",
                    "      strictT = TL.toStrict (TL.reverse ltxt)\n",
                    "      utf8Bytes = TE.encodeUtf8 strictT\n",
                    "      decoded = TE.decodeUtf8' utf8Bytes\n",
                    "      badUtf8 = isLeft (TE.decodeUtf8' (BS.pack [0xff, 0xfe, 0x80]))\n",
                    "  print (TL.length ltxt, BS.length utf8Bytes, decoded == Right strictT, badUtf8, take 12 (BS.unpack utf8Bytes))\n",
                ),
                n = n,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec![
                    "-package".into(),
                    "text".into(),
                    "-package".into(),
                    "bytestring".into(),
                ],
                run_args: Vec::new(),
            }
        }
        // Variant 7: array (Data.Array.Unboxed UArray, runSTUArray, accumArray)
        7 => {
            let n = rng.range_usize(12, 24);
            let xs = gen_int_list(rng, n, -30, 30);
            let k = rng.range_i64(2, 9);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE BangPatterns #-}}\n",
                    "module Main where\n\n",
                    "import Control.Monad (forM_)\n",
                    "import Control.Monad.ST (ST)\n",
                    "import Data.Array.ST (STUArray, newArray, readArray, runSTUArray, writeArray)\n",
                    "import Data.Array.Unboxed (UArray, (!), accumArray, assocs, bounds)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let xs = {xs} :: [Int]\n",
                    "      hist :: UArray Int Int\n",
                    "      hist = accumArray (+) 0 (0, 9) [(abs x `mod` 10, x * {k}) | x <- xs]\n",
                    "      prefix :: UArray Int Int\n",
                    "      prefix = runSTUArray $ do\n",
                    "        a <- newArray (0, 9) 0 :: ST s (STUArray s Int Int)\n",
                    "        writeArray a 0 (hist ! 0)\n",
                    "        forM_ [1 .. 9] $ \\ !i -> do\n",
                    "          p <- readArray a (i - 1)\n",
                    "          writeArray a i (p + hist ! i)\n",
                    "        pure a\n",
                    "  print (bounds hist, assocs hist, assocs prefix)\n",
                ),
                xs = xs,
                k = k,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "array".into()],
                run_args: Vec::new(),
            }
        }
        // Variant 8: mtl + transformers (RWS.Strict, Trans.Except, Trans.Cont callCC, State.Strict)
        8 => {
            let k = rng.range_i64(3, 19);
            let n = rng.range_i64(-8, 14);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import Control.Monad.RWS.Strict (RWS, ask, get, modify', put, runRWS, tell)\n",
                    "import qualified Control.Monad.State.Strict as St\n",
                    "import Control.Monad.Trans.Cont (callCC, runCont)\n",
                    "import Control.Monad.Trans.Except (catchE, runExceptT, throwE)\n",
                    "import Data.Functor.Identity (runIdentity)\n",
                    "import Data.Monoid (Sum(..))\n\n",
                    "rwsWork :: Int -> RWS Int (Sum Int) Int Int\n",
                    "rwsWork d = do\n",
                    "  r <- ask\n",
                    "  modify' (+ r)\n",
                    "  s1 <- get\n",
                    "  tell (Sum (s1 * 2))\n",
                    "  put (s1 + d)\n",
                    "  tell (Sum r)\n",
                    "  get\n\n",
                    "contWork :: Int -> Int\n",
                    "contWork x = runCont (callCC $ \\exit -> do\n",
                    "  let y = x * 2\n",
                    "  if y > 10 then exit (y + 100) else pure ()\n",
                    "  pure (y - 3)) id\n\n",
                    "exceptWork :: Int -> Either String Int\n",
                    "exceptWork x = runIdentity $ runExceptT $\n",
                    "  catchE\n",
                    "    (if x < 0 then throwE \"neg\" else pure (x * 3))\n",
                    "    (\\msg -> pure (length msg + abs x))\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let r1 = runRWS (rwsWork {k}) {k} 1\n",
                    "      r2 = (contWork {n}, contWork ({k} + 10))\n",
                    "      r3 = (exceptWork {n}, exceptWork (-({k})))\n",
                    "      r4 = St.execState (St.modify' (+ {k}) >> St.modify' (* 3)) (2 :: Int)\n",
                    "  print (r1, r2, r3, r4)\n",
                ),
                k = lit_i64(k),
                n = lit_i64(n),
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec![
                    "-package".into(),
                    "mtl".into(),
                    "-package".into(),
                    "transformers".into(),
                ],
                run_args: Vec::new(),
            }
        }
        // Variant 9: deepseq (GHC.Generics + NFData, force, rnf, deepseq)
        9 => {
            let depth = rng.range_i64(3, 6);
            let k = rng.range_i64(2, 15);
            let src = format!(
                concat!(
                    "{{-# LANGUAGE DeriveGeneric #-}}\n",
                    "module Main where\n\n",
                    "import Control.DeepSeq (NFData(..), deepseq, force)\n",
                    "import GHC.Generics (Generic)\n\n",
                    "data Tree a = Leaf !Int a | Node (Tree a) (Tree a) deriving (Eq, Show, Generic)\n",
                    "instance NFData a => NFData (Tree a)\n\n",
                    "mkTree :: Int -> Int -> Tree Int\n",
                    "mkTree d v\n",
                    "  | d <= 0    = Leaf v (v * {k})\n",
                    "  | otherwise = Node (mkTree (d - 1) (v + 1)) (mkTree (d - 1) (v * 2))\n\n",
                    "sumTree :: Tree Int -> Int\n",
                    "sumTree (Leaf a b) = a + b\n",
                    "sumTree (Node l r) = sumTree l + sumTree r\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let t = force (mkTree {depth} {k})\n",
                    "      xs = [(i, i * {k}) | i <- [1 .. 10 :: Int]]\n",
                    "      u = rnf t\n",
                    "      s = xs `deepseq` (sumTree t + sum (map snd xs))\n",
                    "  print (u, s)\n",
                ),
                k = k,
                depth = depth,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "deepseq".into()],
                run_args: Vec::new(),
            }
        }
        // Variant 10: pretty (Text.PrettyPrint Doc, render, nest, vcat, hsep, hang, punctuate)
        10 => {
            let n = rng.range_i64(3, 7);
            let k = rng.range_i64(2, 19);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import qualified Text.PrettyPrint as PP\n\n",
                    "buildDoc :: Int -> Int -> PP.Doc\n",
                    "buildDoc n k =\n",
                    "  let items = PP.punctuate PP.comma [(PP.text \"v\" PP.<> PP.int i) PP.<+> PP.text \"=\" PP.<+> PP.int (i * k) | i <- [1 .. n]]\n",
                    "      hdr   = PP.hsep [PP.text \"block\", PP.int n, PP.text \"{{\"]\n",
                    "      body  = PP.nest 2 (PP.vcat items)\n",
                    "  in PP.hang hdr 2 (body PP.$$ PP.text \"}}\")\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let out = PP.render (buildDoc {n} {k})\n",
                    "  print (length out, length (lines out), out)\n",
                ),
                n = n,
                k = k,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "pretty".into()],
                run_args: Vec::new(),
            }
        }
        // Variant 11: filepath + time (System.FilePath + Data.Time.Calendar)
        11 => {
            let yr = rng.range_i64(1996, 2032);
            let mo = rng.range_i64(1, 12);
            let dy = rng.range_i64(1, 28);
            let delta = rng.range_i64(-400, 400);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import Data.Time.Calendar (addDays, diffDays, fromGregorian, isLeapYear, toGregorian)\n",
                    "import System.FilePath ((</>), normalise, replaceExtension, splitExtension, takeDirectory, takeFileName)\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  let p1 = normalise (\"/opt/hs\" </> \"sub/./archive.tar.gz\")\n",
                    "      fpInfo = (p1, takeDirectory p1, takeFileName p1, splitExtension p1, replaceExtension p1 \".xz\")\n",
                    "      d1 = fromGregorian {yr} {mo} {dy}\n",
                    "      d2 = addDays {delta} d1\n",
                    "      tInfo = (toGregorian d1, toGregorian d2, diffDays d2 d1, isLeapYear {yr})\n",
                    "  print (fpInfo, tInfo)\n",
                ),
                yr = yr,
                mo = mo,
                dy = dy,
                delta = lit_i64(delta),
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec![
                    "-package".into(),
                    "filepath".into(),
                    "-package".into(),
                    "time".into(),
                ],
                run_args: Vec::new(),
            }
        }
        // Variant 12: advanced stm (TChan, TBQueue, TMVar, orElse, retry, catchSTM)
        _ => {
            let n = rng.range_i64(8, 16);
            let k = rng.range_i64(2, 13);
            let src = format!(
                concat!(
                    "module Main where\n\n",
                    "import Control.Concurrent (forkIO)\n",
                    "import Control.Concurrent.STM\n",
                    "import Control.Exception (Exception)\n",
                    "import Control.Monad (forM_, replicateM)\n",
                    "import Data.Typeable (Typeable)\n",
                    "import Numeric.Natural (Natural)\n\n",
                    "data StmErr = StmErr Int deriving (Eq, Show, Typeable)\n",
                    "instance Exception StmErr\n\n",
                    "main :: IO ()\n",
                    "main = do\n",
                    "  ch1 <- newTChanIO\n",
                    "  ch2 <- atomically (dupTChan ch1)\n",
                    "  atomically $ forM_ [1 .. 4 :: Int] $ \\i -> writeTChan ch1 (i * {k})\n",
                    "  c1 <- atomically $ replicateM 4 (readTChan ch1)\n",
                    "  c2 <- atomically $ replicateM 4 (readTChan ch2)\n",
                    "  tbq <- newTBQueueIO (3 :: Natural)\n",
                    "  _ <- forkIO $ forM_ [1 .. {n} :: Int] $ \\i -> atomically (writeTBQueue tbq (i + {k}))\n",
                    "  qVals <- replicateM {n} (atomically (readTBQueue tbq))\n",
                    "  tmv <- newEmptyTMVarIO\n",
                    "  t1 <- atomically $ takeTMVar tmv `orElse` pure ((-1) :: Int)\n",
                    "  atomically $ putTMVar tmv ({k} * 7)\n",
                    "  t2 <- atomically $ takeTMVar tmv\n",
                    "  t3 <- atomically $ tryTakeTMVar tmv\n",
                    "  tv <- newTVarIO (10 :: Int)\n",
                    "  cRes <- atomically $\n",
                    "    catchSTM\n",
                    "      (do {{ writeTVar tv 999; throwSTM (StmErr {k}); pure (0 :: Int) }})\n",
                    "      (\\(StmErr e) -> do {{ v <- readTVar tv; pure (v + e) }})\n",
                    "  print (c1 == c2, c1, qVals, (t1, t2, t3), cRes)\n",
                ),
                k = k,
                n = n,
            );
            ProgramSpec {
                category: "rw_boot_pkgs",
                files: vec![("Main.hs".into(), src)],
                main_file: "Main.hs".into(),
                extra_flags: vec!["-package".into(), "stm".into()],
                run_args: Vec::new(),
            }
        }
    }
}

pub fn gen_realworld_case(seed: u64, case_id: u64) -> ProgramSpec {
    let mut rng = Rng::new(seed ^ 0xA076_1D64_78BD_642F, case_id);
    let cat = rng.weighted(&[
        ("rw_multimod", 18),
        ("rw_unboxed_st", 14),
        ("rw_monad_stack", 12),
        ("rw_gadt_poly", 11),
        ("rw_gc_data", 11),
        ("rw_concurrency", 10),
        ("rw_boot_pkgs", 16),
        ("rw_template_haskell", 14),
        ("rw_exceptions_async", 11),
        ("rw_ffi_bytes", 12),
        ("rw_generics_deriving_rt", 11),
        ("rw_numeric_float_bits", 10),
    ]);
    match cat {
        "rw_multimod" => gen_multimod(&mut rng),
        "rw_unboxed_st" => gen_unboxed_st(&mut rng),
        "rw_monad_stack" => gen_monad_stack(&mut rng),
        "rw_gadt_poly" => gen_gadt_poly(&mut rng),
        "rw_gc_data" => gen_gc_data(&mut rng),
        "rw_concurrency" => gen_concurrency(&mut rng),
        "rw_boot_pkgs" => gen_boot_pkgs(&mut rng),
        "rw_template_haskell" => crate::gen_realworld_extra::gen_template_haskell(&mut rng),
        "rw_exceptions_async" => crate::gen_realworld_extra::gen_exceptions_async(&mut rng),
        "rw_ffi_bytes" => crate::gen_realworld_extra::gen_ffi_bytes(&mut rng),
        "rw_generics_deriving_rt" => crate::gen_realworld_extra::gen_generics_deriving_rt(&mut rng),
        _ => crate::gen_realworld_extra::gen_numeric_float_bits(&mut rng),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeSet;

    #[test]
    fn realworld_generation_is_deterministic_and_covers_all_categories() {
        let mut seen = BTreeSet::new();
        let mut saw_hs_boot = false;
        let mut saw_th_pkg = false;
        for id in 0..600 {
            let a = gen_realworld_case(1, id);
            let b = gen_realworld_case(1, id);
            assert_eq!(a.category, b.category);
            assert_eq!(a.files, b.files);
            assert_eq!(a.extra_flags, b.extra_flags);
            assert_eq!(a.run_args, b.run_args);
            assert!(a.files.iter().any(|(f, _)| f == &a.main_file));
            assert!(a.files.iter().all(|(_, src)| !src.trim().is_empty()));
            if a.files.iter().any(|(f, _)| f.ends_with(".hs-boot")) {
                saw_hs_boot = true;
            }
            if a.extra_flags.iter().any(|fl| fl == "template-haskell") {
                saw_th_pkg = true;
            }
            seen.insert(a.category);
        }
        assert_eq!(
            seen.len(),
            12,
            "expected all 12 realworld categories, got {seen:?}"
        );
        assert!(saw_hs_boot, "expected at least one .hs-boot multi-module case");
        assert!(saw_th_pkg, "expected at least one template-haskell case");
    }
}
