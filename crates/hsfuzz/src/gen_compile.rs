//! Front-end, type-system, and extension edge-case generator for compile-time differential fuzzing.

use crate::gen_run::{gen_typed_case, render_typed_batch};
use crate::rng::Rng;

fn lang_pragma(exts: &[&str]) -> String {
    if exts.is_empty() {
        String::new()
    } else {
        format!("{{-# LANGUAGE {} #-}}\n", exts.join(", "))
    }
}

fn gen_typeclasses(rng: &mut Rng) -> String {
    let mut exts = vec!["MultiParamTypeClasses", "FlexibleInstances", "FlexibleContexts"];
    if rng.pct(65) {
        exts.push("FunctionalDependencies");
    }
    if rng.pct(55) {
        exts.push("UndecidableInstances");
    }
    if rng.pct(55) {
        exts.push("GeneralizedNewtypeDeriving");
    }
    if rng.pct(50) {
        exts.push("StandaloneDeriving");
    }
    if rng.pct(45) {
        exts.push("DerivingVia");
    }
    if rng.pct(20) && !exts.is_empty() {
        let i = rng.range_usize(0, exts.len() - 1);
        exts.remove(i);
    }
    let pragma = lang_pragma(&exts);

    match rng.range_usize(0, 3) {
        0 => {
            let fundep = if rng.pct(65) {
                " | a -> b"
            } else if rng.pct(40) {
                " | a -> b, b -> a"
            } else {
                ""
            };
            let ov1 = *rng.choose(&["", "{-# OVERLAPPABLE #-} ", "{-# OVERLAPPING #-} "]);
            let ov2 = *rng.choose(&["", "{-# OVERLAPPING #-} ", "{-# INCOHERENT #-} "]);
            let extra = if rng.pct(35) {
                "instance Conv Int Bool where conv n = n > 0\n"
            } else {
                ""
            };
            let dup = if rng.pct(25) {
                "instance Conv Int Int where conv x = x + 1\n"
            } else {
                ""
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "class Conv a b{fundep} where\n",
                    "  conv :: a -> b\n",
                    "instance {ov1}Conv a a where\n",
                    "  conv x = x\n",
                    "instance {ov2}Conv Int Integer where\n",
                    "  conv = toInteger\n",
                    "{extra}{dup}",
                    "useC :: Int -> Integer\n",
                    "useC = conv\n",
                    "main :: IO ()\n",
                    "main = print (useC 7, conv (3 :: Int) :: Int)\n",
                ),
                pragma = pragma,
                fundep = fundep,
                ov1 = ov1,
                ov2 = ov2,
                extra = extra,
                dup = dup,
            )
        }
        1 => {
            let impl_b = if rng.pct(70) {
                "  m2 x = m1 x + 1\n"
            } else {
                ""
            };
            let body = if rng.pct(35) {
                "class B a => A a where m1 :: a -> Int\nclass A a => B a where m2 :: a -> Int\n"
            } else {
                "class Eq a => A a where\n  m1 :: a -> Int\n  m1 _ = 0\nclass A a => B a where\n  m2 :: a -> Int\n  m2 x = m1 x\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "{body}",
                    "newtype W = W Int deriving (Eq, Show)\n",
                    "instance A W where m1 (W n) = n\n",
                    "instance B W where\n{impl_b}",
                    "main :: IO ()\n",
                    "main = print (m2 (W 5))\n",
                ),
                pragma = pragma,
                body = body,
                impl_b = impl_b,
            )
        }
        2 => {
            let phantom = if rng.pct(35) { " a" } else { "" };
            let via = if rng.pct(50) {
                "deriving (Eq, Show, Num) via Int"
            } else {
                "deriving (Eq, Show, Num)"
            };
            let standalone = if rng.pct(60) {
                "deriving instance Ord Wrap\n"
            } else {
                ""
            };
            let fam_block = if rng.pct(50) {
                "class Bad a where bad :: a -> Int\ninstance Bad Int where bad x = x\nderiving instance Bad Wrap\n"
            } else {
                "class Bad a where bad :: a -> Int\ninstance Bad Int where bad x = x\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "newtype Wrap{phantom} = Wrap Int {via}\n",
                    "{standalone}{fam_block}",
                    "main :: IO ()\n",
                    "main = print (Wrap 1 + Wrap 2)\n",
                ),
                pragma = pragma,
                phantom = phantom,
                via = via,
                standalone = standalone,
                fam_block = fam_block,
            )
        }
        _ => {
            let ov = *rng.choose(&["", "{-# OVERLAPPING #-} ", "{-# OVERLAPPABLE #-} "]);
            let t2 = *rng.choose(&["[Char]", "[a]", "Maybe Int", "(a, a)"]);
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "class Tag a where tag :: a -> Int\n",
                    "instance Tag [a] where tag xs = length xs\n",
                    "instance {ov}Tag {t2} where tag _ = 42\n",
                    "main :: IO ()\n",
                    "main = print (tag \"abc\", tag ([1, 2] :: [Int]))\n",
                ),
                pragma = pragma,
                ov = ov,
                t2 = t2,
            )
        }
    }
}

fn gen_gadts_tf(rng: &mut Rng) -> String {
    let mut exts = vec![
        "GADTs",
        "TypeFamilies",
        "RankNTypes",
        "ScopedTypeVariables",
        "TypeApplications",
    ];
    if rng.pct(60) {
        exts.push("DataKinds");
    }
    if rng.pct(40) {
        exts.push("ExistentialQuantification");
    }
    if rng.pct(20) {
        let i = rng.range_usize(0, exts.len() - 1);
        exts.remove(i);
    }
    let pragma = lang_pragma(&exts);

    match rng.range_usize(0, 3) {
        0 => {
            let sig = if rng.pct(75) { "eval :: Expr a -> a\n" } else { "" };
            let bad_ret = if rng.pct(25) {
                "eval (EInt n) = n > 0\n"
            } else {
                "eval (EInt n) = n\n"
            };
            let un_some = if rng.pct(35) {
                "unSome (Some x) = x\n"
            } else {
                "unSome (Some x) = show x\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data Expr a where\n",
                    "  EInt  :: Int -> Expr Int\n",
                    "  EBool :: Bool -> Expr Bool\n",
                    "  EAdd  :: Expr Int -> Expr Int -> Expr Int\n",
                    "  EIf   :: Expr Bool -> Expr a -> Expr a -> Expr a\n",
                    "{sig}{bad_ret}",
                    "eval (EBool b) = b\n",
                    "eval (EAdd x y) = eval x + eval y\n",
                    "eval (EIf c t f) = if eval c then eval t else eval f\n",
                    "data Some = forall a. Show a => Some a\n",
                    "{un_some}",
                    "main :: IO ()\n",
                    "main = print (eval (EIf (EBool True) (EAdd (EInt 2) (EInt 3)) (EInt 9)))\n",
                ),
                pragma = pragma,
                sig = sig,
                bad_ret = bad_ret,
                un_some = un_some,
            )
        }
        1 => {
            let conflict = if rng.pct(30) {
                "type instance Open Int = Bool\n"
            } else {
                ""
            };
            let bad_use = if rng.pct(25) {
                "(1 :: Closed Bool)"
            } else {
                "(True :: Closed Bool)"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "type family Closed a where\n",
                    "  Closed Int  = Int\n",
                    "  Closed Bool = Bool\n",
                    "  Closed [a]  = a\n",
                    "  Closed a    = ()\n",
                    "type family Open a\n",
                    "type instance Open Int = Int\n",
                    "{conflict}",
                    "f :: Closed [Int] -> Open Int\n",
                    "f x = x + 1\n",
                    "main :: IO ()\n",
                    "main = print (f 4, {bad_use})\n",
                ),
                pragma = pragma,
                conflict = conflict,
                bad_use = bad_use,
            )
        }
        2 => {
            let rank_sig = if rng.pct(75) {
                "applyId :: (forall a. a -> a) -> (Int, Bool)\n"
            } else {
                "applyId :: (a -> a) -> (Int, Bool)\n"
            };
            let app_call = if rng.pct(75) {
                "id @Int 5"
            } else {
                "id @Bool (5 :: Int)"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "{rank_sig}",
                    "applyId g = (g 1, g True)\n",
                    "scoped :: forall a. Show a => a -> String\n",
                    "scoped x = let y :: a; y = x in show y\n",
                    "main :: IO ()\n",
                    "main = print (applyId id, {app_call}, scoped (9 :: Int))\n",
                ),
                pragma = pragma,
                rank_sig = rank_sig,
                app_call = app_call,
            )
        }
        _ => {
            let bad_assoc = if rng.pct(25) {
                "  mk x = x > 0\n"
            } else {
                "  mk x = x + 1\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "class Box c where\n",
                    "  type Elem c\n",
                    "  data Store c\n",
                    "  mk :: Elem c -> Elem c\n",
                    "instance Box [a] where\n",
                    "  type Elem [a] = a\n",
                    "  data Store [a] = SList [a]\n",
                    "  mk x = x\n",
                    "instance Box Int where\n",
                    "  type Elem Int = Int\n",
                    "  data Store Int = SInt Int\n",
                    "{bad_assoc}",
                    "main :: IO ()\n",
                    "main = print (mk (3 :: Int))\n",
                ),
                pragma = pragma,
                bad_assoc = bad_assoc,
            )
        }
    }
}

fn gen_linear(rng: &mut Rng) -> String {
    let pragma = if rng.pct(85) {
        "{-# LANGUAGE LinearTypes, GADTs #-}\n"
    } else {
        "{-# LANGUAGE GADTs #-}\n"
    };
    match rng.range_usize(0, 3) {
        0 => {
            let body = *rng.choose(&[
                "x",
                "0",
                "x + x",
                "case x of { 0 -> 1; n -> n }",
                "case b of { True -> x; False -> 0 }",
                "case b of { True -> x; False -> x }",
                "let !y = x in y",
            ]);
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "f :: Bool -> Int %1 -> Int\n",
                    "f b x = {body}\n",
                    "main :: IO ()\n",
                    "main = print (f True 5)\n",
                ),
                pragma = pragma,
                body = body,
            )
        }
        1 => {
            let body = *rng.choose(&[
                "case p of P a b -> P b a",
                "case p of P a b -> P a a",
                "case p of P a _ -> P a a",
                "case p of P a b -> P (id a) b",
            ]);
            let arrow = if rng.pct(70) { "%1 ->" } else { "->" };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data P a b where\n",
                    "  P :: a {arrow} b {arrow} P a b\n",
                    "swap :: P a b %1 -> P b a\n",
                    "swap p = {body}\n",
                    "main :: IO ()\n",
                    "main = pure ()\n",
                ),
                pragma = pragma,
                arrow = arrow,
                body = body,
            )
        }
        2 => {
            let body = *rng.choose(&["f x", "f (f x)", "let y = x in f y"]);
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "app :: (a %m -> b) -> a %m -> b\n",
                    "app f x = {body}\n",
                    "main :: IO ()\n",
                    "main = print (app (+ (1 :: Int)) 4)\n",
                ),
                pragma = pragma,
                body = body,
            )
        }
        _ => {
            let body = *rng.choose(&[
                "(\\y -> x + y) 1",
                "let g = \\y -> x + y in g 1 + g 2",
                "let g _ = x in g True",
            ]);
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "cap :: Int %1 -> Int\n",
                    "cap x = {body}\n",
                    "main :: IO ()\n",
                    "main = print (cap 7)\n",
                ),
                pragma = pragma,
                body = body,
            )
        }
    }
}

fn gen_records_names(rng: &mut Rng) -> String {
    let candidates = [
        "DuplicateRecordFields",
        "OverloadedRecordDot",
        "RecordWildCards",
        "NamedFieldPuns",
        "DisambiguateRecordFields",
    ];
    let mut exts = Vec::new();
    for e in candidates {
        if rng.pct(65) {
            exts.push(e);
        }
    }
    let pragma = lang_pragma(&exts);

    match rng.range_usize(0, 2) {
        0 => {
            let acc = *rng.choose(&[
                "r.x",
                "x r",
                "case r of R1{..} -> x + y",
                "case r of R1{x} -> x",
            ]);
            let upd = *rng.choose(&["r { x = 9 }", "r { x = 9, y = 10 }", "r { z = 9 }"]);
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data R1 = R1 {{ x :: Int, y :: Int }} deriving Show\n",
                    "data R2 = R2 {{ x :: Bool, z :: Int }} deriving Show\n",
                    "useR :: R1 -> (Int, R1)\n",
                    "useR r = ({acc}, {upd})\n",
                    "main :: IO ()\n",
                    "main = print (useR (R1 1 2))\n",
                ),
                pragma = pragma,
                acc = acc,
                upd = upd,
            )
        }
        1 => {
            let f1 = *rng.choose(&["infixl", "infixr", "infix"]);
            let p1 = rng.range_i64(4, 8);
            let f2 = *rng.choose(&["infixl", "infixr", "infix"]);
            let p2 = rng.range_i64(4, 8);
            let expr = *rng.choose(&[
                "1 <+> 2 <+> 3",
                "1 <+> 2 <*> 3",
                "1 <*> 2 <+> 3",
                "(<+> 2) 3",
                "(2 <+>) 3",
                "- 1 <+> 2",
            ]);
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "{f1} {p1} <+>\n",
                    "{f2} {p2} <*>\n",
                    "(<+>) :: Int -> Int -> Int\n",
                    "a <+> b = a * 2 - b\n",
                    "(<*>) :: Int -> Int -> Int\n",
                    "a <*> b = a + b * 3\n",
                    "main :: IO ()\n",
                    "main = print ({expr})\n",
                ),
                pragma = pragma,
                f1 = f1,
                p1 = p1,
                f2 = f2,
                p2 = p2,
                expr = expr,
            )
        }
        _ => {
            let upd = *rng.choose(&["a = 10", "b = True", "a = 10, b = True"]);
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data S = S1 {{ a :: Int }} | S2 {{ a :: Int, b :: Bool }} deriving Show\n",
                    "f :: S -> S\n",
                    "f s = s {{ {upd} }}\n",
                    "main :: IO ()\n",
                    "main = print (f (S1 1), f (S2 2 False))\n",
                ),
                pragma = pragma,
                upd = upd,
            )
        }
    }
}

fn gen_patterns_syntax(rng: &mut Rng) -> String {
    let mut exts = vec![
        "PatternSynonyms",
        "ViewPatterns",
        "BangPatterns",
        "LambdaCase",
        "MultiWayIf",
    ];
    for e in [
        "Strict",
        "StrictData",
        "NegativeLiterals",
        "LexicalNegation",
        "NumericUnderscores",
        "BinaryLiterals",
        "BlockArguments",
    ] {
        if rng.pct(40) {
            exts.push(e);
        }
    }
    if rng.pct(15) {
        let i = rng.range_usize(0, exts.len() - 1);
        exts.remove(i);
    }
    let pragma = lang_pragma(&exts);

    match rng.range_usize(0, 2) {
        0 => {
            let (pdef, use_expr) = match rng.range_usize(0, 2) {
                0 => (
                    "pattern Zero :: Int\npattern Zero = 0\n",
                    "case (0 :: Int) of { Zero -> Zero + 1; n -> n }",
                ),
                1 => (
                    "pattern Pair0 :: Int -> (Int, Int)\npattern Pair0 x <- (0, x) where\n  Pair0 x = (0, x)\n",
                    "case Pair0 5 of { Pair0 n -> n; _ -> 0 }",
                ),
                _ => (
                    "pattern Pos :: Int -> Int\npattern Pos n <- ((\\x -> if x > 0 then Just x else Nothing) -> Just n)\n",
                    "case (3 :: Int) of { Pos n -> n; _ -> 0 }",
                ),
            };
            format!("{pragma}module Main where\n{pdef}main :: IO ()\nmain = print ({use_expr})\n")
        }
        1 => {
            let layout = *rng.choose(&[
                "let x = 1\n      y = x + 2\n  in print (x + y)",
                "let x = 1\n  in do\n    let y = x + 1\n    print y",
                "case (1 :: Int) of\n    0 -> print (0 :: Int)\n    n -> print n",
                "do\n  let x = (1 :: Int)\n  if x > 0\n  then print x\n  else print (0 :: Int)",
                "print $ id do\n    let x = (2 :: Int)\n    x + 3",
            ]);
            format!("{pragma}module Main where\nmain :: IO ()\nmain =\n  {layout}\n")
        }
        _ => {
            let num_lit = *rng.choose(&["-5", "0b1010", "1_000_000", "(- 5)", "id -5"]);
            let extra_alt = if rng.pct(40) { "  C1 -> 1\n" } else { "" };
            let miss_alt = if rng.pct(35) { "" } else { "  C3 -> 3\n" };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data C = C1 | C2 | C3\n",
                    "g :: C -> Int\n",
                    "g = \\case\n",
                    "  C1 -> 1\n",
                    "  C2 -> 2\n",
                    "{extra_alt}{miss_alt}",
                    "main :: IO ()\n",
                    "main = print (g C1, {num_lit} :: Int)\n",
                ),
                pragma = pragma,
                extra_alt = extra_alt,
                miss_alt = miss_alt,
                num_lit = num_lit,
            )
        }
    }
}

fn gen_safe_haskell(rng: &mut Rng) -> String {
    let mode = *rng.choose(&["Safe", "Trustworthy", "Unsafe"]);
    let extra = *rng.choose(&[
        "",
        ", GeneralizedNewtypeDeriving",
        ", OverlappingInstances",
        ", TemplateHaskell",
    ]);
    let mut imp = String::from(*rng.choose(&[
        "import Data.Coerce (coerce)\n",
        "import System.IO.Unsafe (unsafePerformIO)\n",
        "import Data.List (sort)\n",
    ]));
    let use_expr = *rng.choose(&[
        "print (sort [3,1,2 :: Int])",
        "print (unsafePerformIO (pure (1 :: Int)))",
        "print (coerce (1 :: Int) :: Int)",
    ]);
    if use_expr.contains("sort") && !imp.contains("sort") {
        imp.push_str("import Data.List (sort)\n");
    }
    if use_expr.contains("unsafePerformIO") && !imp.contains("unsafePerformIO") {
        imp.push_str("import System.IO.Unsafe (unsafePerformIO)\n");
    }
    if use_expr.contains("coerce") && !imp.contains("coerce") {
        imp.push_str("import Data.Coerce (coerce)\n");
    }
    format!(
        concat!(
            "{{-# LANGUAGE {mode}{extra} #-}}\n",
            "module Main where\n",
            "{imp}",
            "main :: IO ()\n",
            "main = {use_expr}\n",
        ),
        mode = mode,
        extra = extra,
        imp = imp,
        use_expr = use_expr,
    )
}

fn mutate_source(rng: &mut Rng, src: String) -> String {
    match rng.range_usize(0, 5) {
        0 => {
            if src.contains(":: Int") {
                let repl = *rng.choose(&[":: Bool", ":: Char", ":: Integer"]);
                return src.replacen(":: Int", repl, 1);
            }
            src
        }
        1 => {
            if let Some(start) = src.find("{-# LANGUAGE ") {
                if let Some(rel_end) = src[start..].find("#-}") {
                    let end = start + rel_end;
                    let inner = &src[start + 13..end];
                    let mut exts: Vec<&str> =
                        inner.split(',').map(str::trim).filter(|s| !s.is_empty()).collect();
                    if exts.len() > 1 {
                        let i = rng.range_usize(0, exts.len() - 1);
                        exts.remove(i);
                        return format!(
                            "{}{{-# LANGUAGE {} #-}}{}",
                            &src[..start],
                            exts.join(", "),
                            &src[end + 3..]
                        );
                    }
                }
            }
            src
        }
        2 => {
            if src.contains('!') {
                return src.replacen('!', "~", 1);
            }
            if src.contains("~(") {
                return src.replacen("~(", "!(", 1);
            }
            src
        }
        3 => format!("{src}\nunused_fuzz_binding :: Int\nunused_fuzz_binding = 42\n"),
        4 => format!("{src}\nfuzz_bad_pat :: Maybe Int -> Int\nfuzz_bad_pat (Just x) = x\n"),
        _ => src,
    }
}

pub fn gen_compile_case(seed: u64, case_id: u64) -> (&'static str, String) {
    let mut rng = Rng::new(seed ^ 0x517C_C1B7_2722_0A95, case_id);
    let cat = rng.weighted(&[
        ("typeclasses", 20),
        ("gadts_tf", 20),
        ("linear", 18),
        ("records_names", 16),
        ("patterns_syntax", 14),
        ("safe_haskell", 6),
        ("mutated_typed", 14),
    ]);
    let body = match cat {
        "typeclasses" => gen_typeclasses(&mut rng),
        "gadts_tf" => gen_gadts_tf(&mut rng),
        "linear" => gen_linear(&mut rng),
        "records_names" => gen_records_names(&mut rng),
        "patterns_syntax" => gen_patterns_syntax(&mut rng),
        "safe_haskell" => gen_safe_haskell(&mut rng),
        _ => {
            let tc = gen_typed_case(seed, case_id);
            mutate_source(&mut rng, render_typed_batch(&[tc], seed))
        }
    };
    (
        cat,
        format!("-- hsfuzz compile case={case_id} seed={seed} cat={cat}\n{body}"),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn compile_generation_is_deterministic_and_covers_categories() {
        let (c1, s1) = gen_compile_case(99, 17);
        let (c2, s2) = gen_compile_case(99, 17);
        assert_eq!(c1, c2);
        assert_eq!(s1, s2);
        let mut seen = std::collections::BTreeSet::new();
        for id in 0..200 {
            seen.insert(gen_compile_case(1, id).0);
        }
        assert!(seen.len() >= 6, "expected broad category coverage, got {seen:?}");
    }
}
