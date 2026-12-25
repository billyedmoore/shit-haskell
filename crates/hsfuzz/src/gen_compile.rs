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

fn gen_modern_exts(rng: &mut Rng) -> String {
    match rng.range_usize(0, 3) {
        0 => {
            // QuantifiedConstraints + PolyKinds + RankNTypes
            let mut exts = vec!["QuantifiedConstraints", "RankNTypes", "PolyKinds", "FlexibleContexts"];
            if rng.pct(20) {
                exts.remove(0);
            }
            let pragma = lang_pragma(&exts);
            let bad = if rng.pct(30) {
                "showWrap (Wrap (id :: Int -> Int))"
            } else {
                "showWrap (Wrap (Just (42 :: Int)))"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "newtype Wrap f a = Wrap (f a)\n",
                    "showWrap :: (forall x. Show x => Show (f x), Show a) => Wrap f a -> String\n",
                    "showWrap (Wrap fa) = show fa\n",
                    "data Proxy (a :: k) = Proxy\n",
                    "p1 :: Proxy Int\n",
                    "p1 = Proxy\n",
                    "p2 :: Proxy Maybe\n",
                    "p2 = Proxy\n",
                    "main :: IO ()\n",
                    "main = putStrLn ({bad})\n",
                ),
                pragma = pragma,
                bad = bad,
            )
        }
        1 => {
            // TypeOperators + StandaloneKindSignatures + DataKinds
            let mut exts = vec!["TypeOperators", "StandaloneKindSignatures", "DataKinds", "TypeFamilies"];
            if rng.pct(20) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let op_use = if rng.pct(70) {
                "val :: Int :+: Bool\nval = InL 5\n"
            } else {
                "val :: Int :+: Bool\nval = InR 5\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "import Data.Kind (Type)\n",
                    "type (:+:) :: Type -> Type -> Type\n",
                    "data a :+: b = InL a | InR b deriving Show\n",
                    "infixr 6 :+:\n",
                    "{op_use}",
                    "main :: IO ()\n",
                    "main = print val\n",
                ),
                pragma = pragma,
                op_use = op_use,
            )
        }
        2 => {
            // DefaultSignatures + ImplicitParams
            let mut exts = vec!["DefaultSignatures", "ImplicitParams", "FlexibleContexts"];
            if rng.pct(20) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let bad_inst = if rng.pct(35) {
                "data NoShow = NoShow\ninstance Label NoShow\n"
            } else {
                "newtype N = N Int deriving Show\ninstance Label N\n"
            };
            let ip_call = if rng.pct(75) {
                "let ?bias = (10 :: Int) in addBias 5"
            } else {
                "addBias 5"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "class Label a where\n",
                    "  label :: a -> String\n",
                    "  default label :: Show a => a -> String\n",
                    "  label = show\n",
                    "{bad_inst}",
                    "addBias :: (?bias :: Int) => Int -> Int\n",
                    "addBias x = x + ?bias\n",
                    "main :: IO ()\n",
                    "main = print ({ip_call})\n",
                ),
                pragma = pragma,
                bad_inst = bad_inst,
                ip_call = ip_call,
            )
        }
        _ => {
            // LambdaCase / multi-arg \cases + TypeData
            let mut exts = vec!["LambdaCase", "TypeData"];
            if rng.pct(20) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let td_use = if rng.pct(35) {
                "badVal = Red\n"
            } else {
                "data Tagged t = Tagged Int deriving Show\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "type data Color = Red | Green | Blue\n",
                    "{td_use}",
                    "comb :: Int -> Bool -> Int\n",
                    "comb = \\cases\n",
                    "  0 True  -> 1\n",
                    "  n False -> n + 2\n",
                    "  n _     -> n * 3\n",
                    "main :: IO ()\n",
                    "main = print (comb 4 True, comb 4 False)\n",
                ),
                pragma = pragma,
                td_use = td_use,
            )
        }
    }
}

fn gen_deriving_generics(rng: &mut Rng) -> String {
    let mut exts = vec![
        "DerivingStrategies",
        "DeriveGeneric",
        "DeriveAnyClass",
        "DeriveFunctor",
        "DeriveFoldable",
        "DeriveTraversable",
        "GeneralizedNewtypeDeriving",
        "StandaloneDeriving",
    ];
    if rng.pct(20) {
        let i = rng.range_usize(0, exts.len() - 1);
        exts.remove(i);
    }
    let pragma = lang_pragma(&exts);

    match rng.range_usize(0, 2) {
        0 => {
            let strat = *rng.choose(&["stock", "anyclass", "newtype", ""]);
            let cls = *rng.choose(&["Tag", "Eq", "Show"]);
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "import GHC.Generics (Generic)\n",
                    "class Tag a where\n",
                    "  tagOf :: a -> Int\n",
                    "  tagOf _ = 7\n",
                    "data Rec a = Rec Int a\n",
                    "  deriving stock (Eq, Show, Generic, Functor, Foldable, Traversable)\n",
                    "  deriving anyclass (Tag)\n",
                    "newtype W = W Int\n",
                    "  deriving {strat} ({cls})\n",
                    "main :: IO ()\n",
                    "main = print (fmap (+ (1 :: Int)) (Rec 2 3), tagOf (Rec 1 True))\n",
                ),
                pragma = pragma,
                strat = strat,
                cls = cls,
            )
        }
        1 => {
            let bad_functor = if rng.pct(35) {
                "data Contra a = Contra (a -> Int) deriving (Functor)\n"
            } else {
                "data Box a = Empty | Full a (Box a) deriving (Eq, Show, Functor, Foldable, Traversable)\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "{bad_functor}",
                    "main :: IO ()\n",
                    "main = pure ()\n",
                ),
                pragma = pragma,
                bad_functor = bad_functor,
            )
        }
        _ => {
            let ctx = if rng.pct(70) { "Show a => " } else { "" };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data G a = G a (Maybe a)\n",
                    "deriving stock instance {ctx}Show (G a)\n",
                    "main :: IO ()\n",
                    "main = print (G (1 :: Int) (Just 2))\n",
                ),
                pragma = pragma,
                ctx = ctx,
            )
        }
    }
}

fn gen_overloaded_syntax(rng: &mut Rng) -> String {
    match rng.range_usize(0, 2) {
        0 => {
            let mut exts = vec!["OverloadedStrings", "OverloadedLists", "TypeFamilies"];
            if rng.pct(25) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let bad_str = if rng.pct(30) {
                "x :: Int\nx = \"hello\"\n"
            } else {
                "x :: MyStr\nx = \"hello\"\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "import Data.String (IsString(..))\n",
                    "newtype MyStr = MyStr String deriving Show\n",
                    "instance IsString MyStr where fromString = MyStr\n",
                    "{bad_str}",
                    "main :: IO ()\n",
                    "main = print x\n",
                ),
                pragma = pragma,
                bad_str = bad_str,
            )
        }
        1 => {
            let mut exts = vec!["NoFieldSelectors", "OverloadedRecordDot", "DuplicateRecordFields"];
            if rng.pct(25) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let access = *rng.choose(&["p.name", "name p", "p.age + 1", "age p"]);
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data Person = Person {{ name :: String, age :: Int }} deriving Show\n",
                    "data Pet = Pet {{ name :: String, age :: Int }} deriving Show\n",
                    "useP :: Person -> String\n",
                    "useP p = show ({access})\n",
                    "main :: IO ()\n",
                    "main = putStrLn (useP (Person \"Ada\" 36))\n",
                ),
                pragma = pragma,
                access = access,
            )
        }
        _ => {
            let mut exts = vec!["ApplicativeDo", "TupleSections"];
            if rng.pct(25) {
                exts.remove(0);
            }
            let pragma = lang_pragma(&exts);
            let use_dep = if rng.pct(35) {
                "  y <- Just (x + 1)\n"
            } else {
                "  y <- Just (2 :: Int)\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "newtype ApOnly a = ApOnly a deriving (Show, Functor)\n",
                    "instance Applicative ApOnly where\n",
                    "  pure = ApOnly\n",
                    "  ApOnly f <*> ApOnly x = ApOnly (f x)\n",
                    "f :: ApOnly Int\n",
                    "f = do\n",
                    "  a <- ApOnly 10\n",
                    "  b <- ApOnly 20\n",
                    "  pure (a + b)\n",
                    "g :: Maybe (Int, Int)\n",
                    "g = do\n",
                    "  x <- Just (1 :: Int)\n",
                    "{use_dep}",
                    "  pure ((, y) x)\n",
                    "main :: IO ()\n",
                    "main = print (f, g)\n",
                ),
                pragma = pragma,
                use_dep = use_dep,
            )
        }
    }
}

fn gen_type_families_adv(rng: &mut Rng) -> String {
    match rng.range_usize(0, 3) {
        0 => {
            // TypeFamilyDependencies (injective type families: valid & invalid collisions)
            let mut exts = vec!["TypeFamilyDependencies", "TypeFamilies", "AllowAmbiguousTypes"];
            if rng.pct(20) {
                exts.remove(0);
            }
            let pragma = lang_pragma(&exts);
            let bad_eq = if rng.pct(40) {
                "type instance Inj Char = Bool\n"
            } else {
                "type instance Inj Char = Char\n"
            };
            let bad_use = if rng.pct(25) {
                "fromInj (True :: Inj Bool)"
            } else {
                "fromInj (True :: Inj Int)"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "type family Inj a = r | r -> a\n",
                    "type instance Inj Int  = Bool\n",
                    "type instance Inj Bool = Int\n",
                    "{bad_eq}",
                    "fromInj :: Inj a -> Inj a\n",
                    "fromInj x = x\n",
                    "main :: IO ()\n",
                    "main = print ({bad_use})\n",
                ),
                pragma = pragma,
                bad_eq = bad_eq,
                bad_use = bad_use,
            )
        }
        1 => {
            // Closed vs open type families + DataFamilies overlap/arity
            let mut exts = vec!["TypeFamilies", "FlexibleInstances"];
            if rng.pct(15) {
                exts.remove(0);
            }
            let pragma = lang_pragma(&exts);
            let df_extra = match rng.range_usize(0, 2) {
                0 => "data instance DF Bool = DFBool Bool deriving Show\n",
                1 => "data instance DF Int = DFIntDup Bool deriving Show\n",
                _ => "data instance DF Int Bool = DFBadArity deriving Show\n",
            };
            let cf_use = if rng.pct(70) {
                "(5 :: CF [Int])"
            } else {
                "(True :: CF [Int])"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data family DF a\n",
                    "data instance DF Int = DFInt Int deriving Show\n",
                    "{df_extra}",
                    "type family CF a where\n",
                    "  CF [a] = a\n",
                    "  CF a   = Int\n",
                    "main :: IO ()\n",
                    "main = print (DFInt 3, {cf_use})\n",
                ),
                pragma = pragma,
                df_extra = df_extra,
                cf_use = cf_use,
            )
        }
        2 => {
            // Associated data families & type families
            let mut exts = vec!["TypeFamilies", "FlexibleInstances"];
            if rng.pct(15) {
                exts.remove(0);
            }
            let pragma = lang_pragma(&exts);
            let assoc_inst = match rng.range_usize(0, 2) {
                0 => "  type Elem Int = Int\n  data Rep Int = RInt Int\n  repVal (RInt n) = n\n",
                1 => "  type Elem Int = Bool\n  data Rep Int = RInt Int\n  repVal (RInt n) = n\n",
                _ => "  data Rep Int = RInt Int\n  repVal (RInt n) = n\n",
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "class Coll c where\n",
                    "  type Elem c\n",
                    "  data Rep c\n",
                    "  repVal :: Rep c -> Elem c\n",
                    "instance Coll Int where\n",
                    "{assoc_inst}",
                    "main :: IO ()\n",
                    "main = print (repVal (RInt 7))\n",
                ),
                pragma = pragma,
                assoc_inst = assoc_inst,
            )
        }
        _ => {
            // GADT + type family reduction (length-indexed Vec)
            let mut exts = vec!["DataKinds", "GADTs", "TypeFamilies"];
            if rng.pct(20) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let vappend_body = if rng.pct(65) {
                "vappend VNil ys = ys\nvappend (VCons x xs) ys = VCons x (vappend xs ys)\n"
            } else {
                "vappend VNil ys = ys\nvappend (VCons _ xs) ys = vappend xs ys\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data Nat = Z | S Nat\n",
                    "type family Plus (n :: Nat) (m :: Nat) :: Nat where\n",
                    "  Plus 'Z     m = m\n",
                    "  Plus ('S n) m = 'S (Plus n m)\n",
                    "data Vec (n :: Nat) a where\n",
                    "  VNil  :: Vec 'Z a\n",
                    "  VCons :: a -> Vec n a -> Vec ('S n) a\n",
                    "vappend :: Vec n a -> Vec m a -> Vec (Plus n m) a\n",
                    "{vappend_body}",
                    "vhead :: Vec ('S n) a -> a\n",
                    "vhead (VCons x _) = x\n",
                    "main :: IO ()\n",
                    "main = print (vhead (vappend (VCons (1 :: Int) VNil) (VCons 2 VNil)))\n",
                ),
                pragma = pragma,
                vappend_body = vappend_body,
            )
        }
    }
}

fn gen_kinds_roles_apps(rng: &mut Rng) -> String {
    match rng.range_usize(0, 3) {
        0 => {
            // TypeApplications + TypeAbstractions
            let mut exts = vec!["TypeApplications", "TypeAbstractions", "ScopedTypeVariables"];
            if rng.pct(25) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let call = if rng.pct(65) {
                "showAs @Int 42"
            } else {
                "showAs @Bool (42 :: Int)"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "showAs :: forall a. Show a => a -> String\n",
                    "showAs @t x = show (x :: t)\n",
                    "main :: IO ()\n",
                    "main = putStrLn ({call})\n",
                ),
                pragma = pragma,
                call = call,
            )
        }
        1 => {
            // PolyKinds + StandaloneKindSignatures
            let mut exts = vec!["PolyKinds", "StandaloneKindSignatures"];
            if rng.pct(25) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let bad_sig = if rng.pct(35) {
                "type BadK :: Type -> Type\ndata BadK = BadK\n"
            } else {
                "type Fix :: (Type -> Type) -> Type\nnewtype Fix f = Fix (f (Fix f))\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "import Data.Kind (Type)\n",
                    "type KProxy :: k -> Type\n",
                    "data KProxy a = KProxy deriving Show\n",
                    "{bad_sig}",
                    "p1 :: KProxy Int\n",
                    "p1 = KProxy\n",
                    "p2 :: KProxy Maybe\n",
                    "p2 = KProxy\n",
                    "main :: IO ()\n",
                    "main = print (p1, p2)\n",
                ),
                pragma = pragma,
                bad_sig = bad_sig,
            )
        }
        2 => {
            // RoleAnnotations (nominal/representational/phantom) + Coercible
            let mut exts = vec!["RoleAnnotations", "ScopedTypeVariables"];
            if rng.pct(20) {
                exts.remove(0);
            }
            let pragma = lang_pragma(&exts);
            let r_nom = *rng.choose(&["nominal", "representational"]);
            let r_ph = *rng.choose(&["phantom", "nominal"]);
            let use_coerce = match rng.range_usize(0, 1) {
                0 => "let x :: Nom Age; x = Nom (Age 7) in coerce x :: Nom Int",
                _ => "let y :: Phant Int; y = Phant 9 in coerce y :: Phant Bool",
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "import Data.Coerce (coerce)\n",
                    "newtype Age = Age Int deriving Show\n",
                    "type role Nom {r_nom}\n",
                    "newtype Nom a = Nom a deriving Show\n",
                    "type role Phant {r_ph}\n",
                    "data Phant a = Phant Int deriving Show\n",
                    "main :: IO ()\n",
                    "main = print ({use_coerce})\n",
                ),
                pragma = pragma,
                r_nom = r_nom,
                r_ph = r_ph,
                use_coerce = use_coerce,
            )
        }
        _ => {
            // GHC.TypeLits (KnownNat, KnownSymbol, natVal, symbolVal)
            let mut exts = vec!["DataKinds", "TypeApplications", "ScopedTypeVariables"];
            if rng.pct(20) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let n_lit = rng.range_i64(1, 99);
            let nat_call = if rng.pct(70) {
                format!("natVal (Proxy @{n_lit})")
            } else {
                "natVal (Proxy @\"bad\")".into()
            };
            let sym_call = if rng.pct(75) {
                "symbolVal (Proxy @\"hsfuzz\")"
            } else {
                "symbolVal (Proxy @42)"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "import Data.Proxy (Proxy(..))\n",
                    "import GHC.TypeLits (KnownNat, KnownSymbol, natVal, symbolVal)\n",
                    "readN :: KnownNat n => Proxy n -> Integer\n",
                    "readN = natVal\n",
                    "readS :: KnownSymbol s => Proxy s -> String\n",
                    "readS = symbolVal\n",
                    "main :: IO ()\n",
                    "main = print (readN (Proxy @{n_lit}), {nat_call}, readS (Proxy @\"ok\"), {sym_call})\n",
                ),
                pragma = pragma,
                n_lit = n_lit,
                nat_call = nat_call,
                sym_call = sym_call,
            )
        }
    }
}

fn gen_syntax_records_adv(rng: &mut Rng) -> String {
    match rng.range_usize(0, 3) {
        0 => {
            // PatternSynonyms + COMPLETE pragmas (uni/bidirectional, valid & invalid COMPLETE)
            let mut exts = vec!["PatternSynonyms", "ViewPatterns"];
            if rng.pct(15) {
                exts.remove(0);
            }
            let pragma = lang_pragma(&exts);
            let dir = if rng.pct(60) { "=" } else { "<-" };
            let comp = match rng.range_usize(0, 2) {
                0 => "{-# COMPLETE PNeg, PZero, PPos :: NumTag #-}\n",
                1 => "{-# COMPLETE PNeg, PPos :: NumTag #-}\n",
                _ => "{-# COMPLETE PNeg, NoSuchPat :: NumTag #-}\n",
            };
            let expr_use = if rng.pct(45) { "PPos 5" } else { "TZero" };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data NumTag = TNeg Int | TZero | TPos Int deriving Show\n",
                    "pattern PNeg :: Int -> NumTag\n",
                    "pattern PNeg x {dir} TNeg x\n",
                    "pattern PZero :: NumTag\n",
                    "pattern PZero {dir} TZero\n",
                    "pattern PPos :: Int -> NumTag\n",
                    "pattern PPos x {dir} TPos x\n",
                    "{comp}",
                    "evalT :: NumTag -> Int\n",
                    "evalT (PNeg n) = negate n\n",
                    "evalT PZero    = 0\n",
                    "evalT (PPos n) = n\n",
                    "main :: IO ()\n",
                    "main = print (evalT ({expr_use}))\n",
                ),
                pragma = pragma,
                dir = dir,
                comp = comp,
                expr_use = expr_use,
            )
        }
        1 => {
            // OverloadedRecordDot + DuplicateRecordFields + NoFieldSelectors + RecordWildCards
            let mut exts = vec![
                "OverloadedRecordDot",
                "DuplicateRecordFields",
                "NoFieldSelectors",
                "RecordWildCards",
            ];
            if rng.pct(30) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let acc = *rng.choose(&[
                "a.tag",
                "tag a",
                "a.meta.score",
                "case a of ARec{..} -> tag + meta.score",
            ]);
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "data Meta = Meta {{ score :: Int }} deriving Show\n",
                    "data ARec = ARec {{ tag :: Int, meta :: Meta }} deriving Show\n",
                    "data BRec = BRec {{ tag :: Bool, meta :: Meta }} deriving Show\n",
                    "getVal :: ARec -> Int\n",
                    "getVal a = {acc}\n",
                    "main :: IO ()\n",
                    "main = print (getVal (ARec 4 (Meta 9)))\n",
                ),
                pragma = pragma,
                acc = acc,
            )
        }
        2 => {
            // QualifiedDo + TypeData + DefaultSignatures
            let mut exts = vec!["QualifiedDo", "TypeData", "DefaultSignatures"];
            if rng.pct(25) {
                let i = rng.range_usize(0, exts.len() - 1);
                exts.remove(i);
            }
            let pragma = lang_pragma(&exts);
            let qdo = if rng.pct(70) {
                "P.do\n  x <- Just (3 :: Int)\n  P.pure (x + 4)"
            } else {
                "L.do\n  x <- Just (3 :: Int)\n  pure (x + 4)"
            };
            let td = if rng.pct(70) {
                "data ModeTag (m :: Mode) = ModeTag Int deriving Show\n"
            } else {
                "badMode = Fast\n"
            };
            format!(
                concat!(
                    "{pragma}module Main where\n",
                    "import qualified Data.List as L\n",
                    "import qualified Prelude as P\n",
                    "type data Mode = Fast | Safe\n",
                    "{td}",
                    "class Describe a where\n",
                    "  desc :: a -> String\n",
                    "  default desc :: Show a => a -> String\n",
                    "  desc = show\n",
                    "newtype W = W Int deriving Show\n",
                    "instance Describe W\n",
                    "res :: Maybe Int\n",
                    "res = {qdo}\n",
                    "main :: IO ()\n",
                    "main = print (res, desc (W 5))\n",
                ),
                pragma = pragma,
                td = td,
                qdo = qdo,
            )
        }
        _ => {
            // Randomized mixes: StrictData ~, UnboxedSums/Tuples, QuantifiedConstraints,
            // LexicalNegation, fundeps + OverlapMode, StandaloneDeriving, existential skolem escape
            match rng.range_usize(0, 2) {
                0 => {
                    let mut exts = vec!["StrictData", "MagicHash", "UnboxedTuples", "UnboxedSums"];
                    if rng.pct(25) {
                        let i = rng.range_usize(0, exts.len() - 1);
                        exts.remove(i);
                    }
                    let pragma = lang_pragma(&exts);
                    let sum_expr = if rng.pct(70) {
                        "(# 5# | #) :: (# Int# | Int# #)"
                    } else {
                        "(# 5# | | #) :: (# Int# | Int# #)"
                    };
                    format!(
                        concat!(
                            "{pragma}module Main where\n",
                            "import GHC.Exts (Int(..), Int#)\n",
                            "data LazyStrict = LazyStrict ~Int Bool deriving Show\n",
                            "unS :: (# Int# | Int# #) -> Int\n",
                            "unS (# a | #) = I# a\n",
                            "unS (# | b #) = I# b\n",
                            "main :: IO ()\n",
                            "main = print (LazyStrict 1 True, unS ({sum_expr}))\n",
                        ),
                        pragma = pragma,
                        sum_expr = sum_expr,
                    )
                }
                1 => {
                    let mut exts = vec!["QuantifiedConstraints", "LexicalNegation", "RankNTypes"];
                    if rng.pct(35) {
                        let i = rng.range_usize(0, exts.len() - 1);
                        exts.remove(i);
                    }
                    let pragma = lang_pragma(&exts);
                    let neg_expr = *rng.choose(&["negId -5", "negId (-5)", "negId - 5"]);
                    format!(
                        concat!(
                            "{pragma}module Main where\n",
                            "negId :: Int -> Int\n",
                            "negId x = x + 1\n",
                            "showF :: (forall a. Show a => Show (f a)) => f Int -> String\n",
                            "showF = show\n",
                            "main :: IO ()\n",
                            "main = print ({neg_expr}, showF (Just (3 :: Int)))\n",
                        ),
                        pragma = pragma,
                        neg_expr = neg_expr,
                    )
                }
                _ => {
                    let mut exts = vec![
                        "MultiParamTypeClasses",
                        "FunctionalDependencies",
                        "FlexibleInstances",
                        "StandaloneDeriving",
                        "ExistentialQuantification",
                    ];
                    if rng.pct(20) {
                        let i = rng.range_usize(0, exts.len() - 1);
                        exts.remove(i);
                    }
                    let pragma = lang_pragma(&exts);
                    let ov = *rng.choose(&["", "{-# OVERLAPPING #-} ", "{-# OVERLAPPABLE #-} ", "{-# INCOHERENT #-} "]);
                    let skolem = if rng.pct(45) {
                        "unEx (Ex x) = x\n"
                    } else {
                        "unEx (Ex x) = show x\n"
                    };
                    format!(
                        concat!(
                            "{pragma}module Main where\n",
                            "class MapTo a b | a -> b where\n",
                            "  mapTo :: a -> b\n",
                            "instance {ov}MapTo Int Bool where\n",
                            "  mapTo n = n > 0\n",
                            "data Box a = Box a\n",
                            "deriving instance Show a => Show (Box a)\n",
                            "data Ex = forall a. Show a => Ex a\n",
                            "{skolem}",
                            "main :: IO ()\n",
                            "main = print (mapTo (3 :: Int), Box (1 :: Int))\n",
                        ),
                        pragma = pragma,
                        ov = ov,
                        skolem = skolem,
                    )
                }
            }
        }
    }
}

pub fn gen_compile_case(seed: u64, case_id: u64) -> (&'static str, String) {
    let mut rng = Rng::new(seed ^ 0x517C_C1B7_2722_0A95, case_id);
    let cat = rng.weighted(&[
        ("typeclasses", 11),
        ("gadts_tf", 11),
        ("linear", 11),
        ("records_names", 9),
        ("patterns_syntax", 9),
        ("modern_exts", 12),
        ("deriving_generics", 11),
        ("overloaded_syntax", 9),
        ("safe_haskell", 5),
        ("mutated_typed", 10),
        ("type_families_adv", 18),
        ("kinds_roles_apps", 17),
        ("syntax_records_adv", 17),
    ]);
    let body = match cat {
        "typeclasses" => gen_typeclasses(&mut rng),
        "gadts_tf" => gen_gadts_tf(&mut rng),
        "linear" => gen_linear(&mut rng),
        "records_names" => gen_records_names(&mut rng),
        "patterns_syntax" => gen_patterns_syntax(&mut rng),
        "modern_exts" => gen_modern_exts(&mut rng),
        "deriving_generics" => gen_deriving_generics(&mut rng),
        "overloaded_syntax" => gen_overloaded_syntax(&mut rng),
        "safe_haskell" => gen_safe_haskell(&mut rng),
        "type_families_adv" => gen_type_families_adv(&mut rng),
        "kinds_roles_apps" => gen_kinds_roles_apps(&mut rng),
        "syntax_records_adv" => gen_syntax_records_adv(&mut rng),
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
        for id in 0..600 {
            let (cat, src) = gen_compile_case(1, id);
            assert!(src.contains("module Main where"), "missing module header for {cat}");
            seen.insert(cat);
        }
        assert_eq!(
            seen.len(),
            13,
            "expected all 13 compile categories, got {seen:?}"
        );
    }
}
