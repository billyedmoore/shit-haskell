//! Type-directed well-typed Haskell AST generator for runtime differential fuzzing.

use std::fmt::Write as _;

use crate::rng::Rng;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Ty {
    Int,
    Integer,
    Word,
    Bool,
    Char,
    Double,
    Adt,
    Rec,
    Newtype,
    Maybe(Box<Ty>),
    List(Box<Ty>),
    Pair(Box<Ty>, Box<Ty>),
    Either(Box<Ty>, Box<Ty>),
    Fun(Box<Ty>, Box<Ty>),
}

impl Ty {
    pub fn hs(&self) -> String {
        match self {
            Ty::Int => "Int".into(),
            Ty::Integer => "Integer".into(),
            Ty::Word => "Word".into(),
            Ty::Bool => "Bool".into(),
            Ty::Char => "Char".into(),
            Ty::Double => "Double".into(),
            Ty::Adt => "FADT".into(),
            Ty::Rec => "FRec".into(),
            Ty::Newtype => "FNT".into(),
            Ty::Maybe(a) => format!("(Maybe {})", a.hs()),
            Ty::List(a) => format!("[{}]", a.hs()),
            Ty::Pair(a, b) => format!("({}, {})", a.hs(), b.hs()),
            Ty::Either(a, b) => format!("(Either {} {})", a.hs(), b.hs()),
            Ty::Fun(a, b) => format!("({} -> {})", a.hs(), b.hs()),
        }
    }

    fn is_eq_ord(&self) -> bool {
        match self {
            Ty::Fun(_, _) => false,
            Ty::Maybe(a) | Ty::List(a) => a.is_eq_ord(),
            Ty::Pair(a, b) | Ty::Either(a, b) => a.is_eq_ord() && b.is_eq_ord(),
            _ => true,
        }
    }
}

pub fn hs_int(n: i64) -> String {
    if n < 0 {
        format!("({n})")
    } else {
        n.to_string()
    }
}

fn hs_char(c: char) -> String {
    match c {
        '\\' => "'\\\\'".into(),
        '\'' => "'\\''".into(),
        '\n' => "'\\n'".into(),
        '\t' => "'\\t'".into(),
        other => format!("'{other}'"),
    }
}

#[derive(Clone, Debug)]
pub struct TypedCase {
    pub case_id: u64,
    pub decls: String,
    pub expr: String,
    pub expr_type: Ty,
}

const TYPED_HEADER: &str = r#"{-# LANGUAGE BangPatterns, LambdaCase, MultiWayIf, NamedFieldPuns, PatternGuards, RecordWildCards, ScopedTypeVariables, TupleSections, UnboxedSums, UnboxedTuples, ViewPatterns #-}
module Main where
import Control.Exception (SomeException, evaluate, try)
import Control.Monad.ST (runST)
import Data.Bits (countLeadingZeros, countTrailingZeros, popCount, rotateL, rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (chr, ord, toUpper)
import Data.Int (Int16, Int32, Int8)
import Data.List (foldl', sort)
import Data.STRef (modifySTRef', newSTRef, readSTRef)
import Data.Word (Word16, Word32, Word64, Word8, byteSwap16, byteSwap32, byteSwap64)
import Numeric.Natural (Natural)

data FADT = FTA !Int | FTB Bool (Maybe Int) | FTC FADT FADT deriving (Eq, Ord, Show)
data FRec = FRec { rfA :: !Int, rfB :: Bool, rfC :: Int } deriving (Eq, Ord, Show)
newtype FNT = FNT Int deriving (Eq, Ord, Show)
data FBig
  = FB0 !Int | FB1 !Int !Int | FB2 Bool | FB3 Char | FB4 !Int
  | FB5 !Int !Bool | FB6 | FB7 !Int | FB8 !Int !Int | FB9 !Word8
  deriving (Eq, Ord, Show)

mkFBig :: Int -> FBig
mkFBig !n = case n `mod` 10 of
  0 -> FB0 n
  1 -> FB1 n (n + 1)
  2 -> FB2 (even n)
  3 -> FB3 (chr (65 + (abs n `mod` 26)))
  4 -> FB4 (n * 2)
  5 -> FB5 n (n > 0)
  6 -> FB6
  7 -> FB7 (n - 3)
  8 -> FB8 (n + 2) (n * 3)
  _ -> FB9 (fromIntegral n)

evalFBig :: FBig -> Int
evalFBig = \case
  FB0 a     -> a + 1
  FB1 a b   -> a * 2 - b
  FB2 b     -> if b then 17 else -17
  FB3 c     -> ord c
  FB4 a     -> a - 7
  FB5 a b   -> if b then a + 5 else -a
  FB6       -> 42
  FB7 a     -> a * 3
  FB8 a b   -> xor a b
  FB9 w     -> fromIntegral (rotateL w 2)

{-# NOINLINE ubPair3 #-}
ubPair3 :: Int -> (# Int, Int, Int #)
ubPair3 !x = (# x + 1, x * 3 - 2, xor x 0x55 #)

{-# NOINLINE ubSum3 #-}
ubSum3 :: Int -> (# Int | Bool | Char #)
ubSum3 !x = case x `mod` 3 of
  0 -> (# x * 2 + 1 | | #)
  1 -> (# | even x | #)
  _ -> (# | | chr (65 + (abs x `mod` 26)) #)

evalFADT :: FADT -> Int
evalFADT = \case
  FTA n -> n * 3 - 1
  FTB True (Just m) -> m + 2
  FTB b _ -> if b then 1 else -1
  FTC l r -> evalFADT l - evalFADT r + 1

safeShow :: Show a => a -> IO String
safeShow x = do
  r <- try (let s = show x in length s `seq` pure s) :: IO (Either SomeException String)
  pure $ case r of
    Left _  -> "EXC"
    Right s -> "OK:" ++ s

"#;

struct TypedGen {
    rng: Rng,
    k: u64,
    vn: u32,
    decls: Vec<String>,
    top_env: Vec<(String, Ty)>,
}

impl TypedGen {
    fn new(seed: u64, case_id: u64) -> Self {
        Self {
            rng: Rng::new(seed, case_id),
            k: case_id,
            vn: 0,
            decls: Vec::new(),
            top_env: Vec::new(),
        }
    }

    fn fresh(&mut self, prefix: &str) -> String {
        self.vn += 1;
        format!("{prefix}_{}_{}", self.k, self.vn)
    }

    fn rand_base_type(&mut self) -> Ty {
        match self.rng.weighted(&[
            (0u8, 30),
            (1, 18),
            (2, 14),
            (3, 10),
            (4, 10),
            (5, 8),
            (6, 14),
            (7, 14),
            (8, 10),
        ]) {
            0 => Ty::Int,
            1 => Ty::Bool,
            2 => Ty::Integer,
            3 => Ty::Word,
            4 => Ty::Char,
            5 => Ty::Double,
            6 => Ty::Adt,
            7 => Ty::Rec,
            _ => Ty::Newtype,
        }
    }

    fn rand_type(&mut self, depth: u8) -> Ty {
        if depth == 0 || self.rng.pct(55) {
            return self.rand_base_type();
        }
        match self.rng.range_usize(0, 3) {
            0 => Ty::Maybe(Box::new(self.rand_type(depth - 1))),
            1 => Ty::List(Box::new(self.rand_type(depth - 1))),
            2 => Ty::Pair(
                Box::new(self.rand_type(depth - 1)),
                Box::new(self.rand_type(depth - 1)),
            ),
            _ => Ty::Either(
                Box::new(self.rand_type(depth - 1)),
                Box::new(self.rand_type(depth - 1)),
            ),
        }
    }

    fn build_helpers(&mut self) {
        let k = self.k;
        let m1 = self.rng.range_i64(2, 7);
        self.decls.push(format!(
            "viewI_{k} :: Int -> (Int, Int)\nviewI_{k} x = (x `mod` {m1}, x `div` {m1})"
        ));
        self.top_env
            .push(("evalFADT".into(), Ty::Fun(Box::new(Ty::Adt), Box::new(Ty::Int))));
        self.top_env.push((
            format!("viewI_{k}"),
            Ty::Fun(
                Box::new(Ty::Int),
                Box::new(Ty::Pair(Box::new(Ty::Int), Box::new(Ty::Int))),
            ),
        ));

        let n_fns = self.rng.range_usize(1, 2);
        let arg_pool = [
            Ty::Int,
            Ty::Bool,
            Ty::Rec,
            Ty::Pair(Box::new(Ty::Int), Box::new(Ty::Int)),
            Ty::Maybe(Box::new(Ty::Int)),
        ];
        let ret_pool = [
            Ty::Int,
            Ty::Bool,
            Ty::Integer,
            Ty::Pair(Box::new(Ty::Int), Box::new(Ty::Bool)),
        ];

        for i in 0..n_fns {
            let fn_name = format!("fn_{k}_{i}");
            let arg_t = self.rng.choose(&arg_pool).clone();
            let ret_t = self.rng.choose(&ret_pool).clone();
            let p = self.fresh("p");
            let mut fenv = self.top_env.clone();
            fenv.push((p.clone(), arg_t.clone()));
            let body = self.gen_expr(&ret_t, &fenv, 2);
            let bang = if self.rng.pct(30) { "!" } else { "" };

            if arg_t == Ty::Int && self.rng.pct(50) {
                let ks = self.rng.sample_unique(&[-3i64, -2, -1, 0, 1, 2, 3, 4], 2);
                let (k1, k2) = (ks[0], ks[1]);
                let top_snap = self.top_env.clone();
                let b1 = self.gen_expr(&ret_t, &top_snap, 1);
                let b2 = self.gen_expr(&ret_t, &fenv, 1);
                let arg_hs = arg_t.hs();
                let ret_hs = ret_t.hs();
                let k1_s = hs_int(k1);
                let k2_s = hs_int(k2);
                self.decls.push(format!(
                    "{fn_name} :: {arg_hs} -> {ret_hs}\n{fn_name} {k1_s} = {b1}\n{fn_name} {bang}{p}\n  | {p} == {k2_s} = {b2}\n  | otherwise = {body}"
                ));
            } else {
                self.decls.push(format!(
                    "{fn_name} :: {} -> {}\n{fn_name} {bang}{p} = {body}",
                    arg_t.hs(),
                    ret_t.hs()
                ));
            }
            self.top_env
                .push((fn_name, Ty::Fun(Box::new(arg_t), Box::new(ret_t))));
        }
    }

    fn gen_literal(&mut self, t: &Ty) -> String {
        match t {
            Ty::Int => match self.rng.weighted(&[
                (0u8, 65),
                (1, 8),
                (2, 8),
                (3, 6),
                (4, 6),
                (5, 4),
                (6, 3),
            ]) {
                0 => hs_int(self.rng.range_i64(-12, 12)),
                1 => "(0 :: Int)".into(),
                2 => "(-1 :: Int)".into(),
                3 => "(maxBound :: Int)".into(),
                4 => "(minBound :: Int)".into(),
                5 => "(maxBound - 1 :: Int)".into(),
                _ => "(minBound + 1 :: Int)".into(),
            },
            Ty::Integer => match self
                .rng
                .weighted(&[(0u8, 45), (1, 18), (2, 15), (3, 12), (4, 10)])
            {
                0 => format!("({} :: Integer)", self.rng.range_i64(-20, 20)),
                1 => "(10000000000000000000000007 :: Integer)".into(),
                2 => "(-9999999999999999999999991 :: Integer)".into(),
                3 => "((2 :: Integer) ^ (65 :: Int) - 1)".into(),
                _ => "(-((2 :: Integer) ^ (100 :: Int)))".into(),
            },
            Ty::Word => match self.rng.weighted(&[(0u8, 75), (1, 10), (2, 15)]) {
                0 => format!("({} :: Word)", self.rng.range_i64(0, 30)),
                1 => "(0 :: Word)".into(),
                _ => "(maxBound :: Word)".into(),
            },
            Ty::Bool => if self.rng.pct(50) { "True" } else { "False" }.into(),
            Ty::Char => {
                let c = *self.rng.choose(&['a', 'b', 'z', '0', '9', '\n', '\'', '\\', ' ']);
                hs_char(c)
            }
            Ty::Double => (*self.rng.choose(&[
                "(0.0 :: Double)",
                "(-0.0 :: Double)",
                "(1.0 :: Double)",
                "(-1.5 :: Double)",
                "(2.25 :: Double)",
                "(0.125 :: Double)",
                "(1024.0 :: Double)",
                "((1.0 :: Double) / 0.0)",
                "((-1.0 :: Double) / 0.0)",
                "((0.0 :: Double) / 0.0)",
            ]))
            .into(),
            Ty::Maybe(inner) => {
                if self.rng.pct(35) {
                    format!("(Nothing :: {})", t.hs())
                } else {
                    format!("(Just ({}))", self.gen_literal(inner))
                }
            }
            Ty::List(elem) => {
                let n = self.rng.range_usize(0, 3);
                if n == 0 {
                    format!("([] :: {})", t.hs())
                } else {
                    let elems: Vec<String> = (0..n).map(|_| self.gen_literal(elem)).collect();
                    format!("[{}]", elems.join(", "))
                }
            }
            Ty::Pair(a, b) => format!("({}, {})", self.gen_literal(a), self.gen_literal(b)),
            Ty::Either(a, b) => {
                if self.rng.pct(50) {
                    format!("(Left ({}) :: {})", self.gen_literal(a), t.hs())
                } else {
                    format!("(Right ({}) :: {})", self.gen_literal(b), t.hs())
                }
            }
            Ty::Adt => match self.rng.range_usize(0, 2) {
                0 => format!("(FTA {})", hs_int(self.rng.range_i64(-8, 8))),
                1 => format!(
                    "(FTB {} {})",
                    self.gen_literal(&Ty::Bool),
                    self.gen_literal(&Ty::Maybe(Box::new(Ty::Int)))
                ),
                _ => format!(
                    "(FTC (FTA {}) (FTA {}))",
                    hs_int(self.rng.range_i64(-5, 5)),
                    hs_int(self.rng.range_i64(-5, 5))
                ),
            },
            Ty::Rec => {
                let fields = vec![
                    format!("rfA = {}", hs_int(self.rng.range_i64(-9, 9))),
                    format!("rfB = {}", self.gen_literal(&Ty::Bool)),
                    format!("rfC = {}", hs_int(self.rng.range_i64(-9, 9))),
                ];
                let perm = self.rng.sample_unique(&fields, 3);
                format!("(FRec {{ {} }})", perm.join(", "))
            }
            Ty::Newtype => format!("(FNT {})", hs_int(self.rng.range_i64(-9, 9))),
            Ty::Fun(_, ret) => {
                let v = self.fresh("x");
                format!("(\\{v} -> {})", self.gen_literal(ret))
            }
        }
    }

    fn gen_expr(&mut self, t: &Ty, env: &[(String, Ty)], depth: u8) -> String {
        let matching: Vec<&str> = env
            .iter()
            .filter_map(|(n, vt)| if vt == t { Some(n.as_str()) } else { None })
            .collect();

        if depth == 0 {
            if !matching.is_empty() && self.rng.pct(55) {
                return (*self.rng.choose(&matching)).to_string();
            }
            return self.gen_literal(t);
        }

        if self.rng.pct(3) {
            return format!("(error \"bot_{}\" :: {})", self.k, t.hs());
        }

        let var_w = if matching.is_empty() { 0 } else { 18 };
        let form = self.rng.weighted(&[
            (0u8, var_w), // var
            (1, 10),      // lit
            (2, 14),      // if
            (3, 8),       // multiway_if
            (4, 16),      // let
            (5, 18),      // case
            (6, 14),      // app
            (7, 8),       // seq_probe
            (8, 34),      // type_spec
        ]);

        match form {
            0 => (*self.rng.choose(&matching)).to_string(),
            1 => self.gen_literal(t),
            2 => {
                let c = self.gen_expr(&Ty::Bool, env, depth - 1);
                let e1 = self.gen_expr(t, env, depth - 1);
                let e2 = self.gen_expr(t, env, depth - 1);
                format!("(if {c} then {e1} else {e2})")
            }
            3 => {
                let c1 = self.gen_expr(&Ty::Bool, env, depth - 1);
                let c2 = self.gen_expr(&Ty::Bool, env, depth - 1);
                let e1 = self.gen_expr(t, env, depth - 1);
                let e2 = self.gen_expr(t, env, depth - 1);
                let e3 = self.gen_expr(t, env, depth - 1);
                format!("(if | {c1} -> {e1} | {c2} -> {e2} | otherwise -> {e3})")
            }
            4 => self.gen_let(t, env, depth),
            5 => self.gen_case(t, env, depth),
            6 => {
                let funs: Vec<(&str, &Ty)> = env
                    .iter()
                    .filter_map(|(n, vt)| match vt {
                        Ty::Fun(a, r) if r.as_ref() == t => Some((n.as_str(), a.as_ref())),
                        _ => None,
                    })
                    .collect();
                if !funs.is_empty() && self.rng.pct(60) {
                    let (fn_name, arg_t) = *self.rng.choose(&funs);
                    let arg = self.gen_expr(arg_t, env, depth - 1);
                    return format!("({fn_name} ({arg}))");
                }
                let arg_t = self.rand_base_type();
                let x = self.fresh("a");
                let bang = self.rng.pct(25);
                let mut nenv = env.to_vec();
                nenv.push((x.clone(), arg_t.clone()));
                let body = self.gen_expr(t, &nenv, depth - 1);
                let arg = self.gen_expr(&arg_t, env, depth - 1);
                let op = if self.rng.pct(40) { " $ " } else { " " };
                let pat = if bang { format!("!{x}") } else { x };
                format!("((\\ {pat} -> {body}){op}({arg}))")
            }
            7 => {
                let probe_kind = self.rng.range_usize(0, 3);
                let res = self.gen_expr(t, env, depth - 1);
                if probe_kind == 2 && self.rng.pct(35) {
                    let (a, b) = (self.fresh("la"), self.fresh("lb"));
                    return format!(
                        "(let ~({a}, {b}) = (error \"lazy_{}\" :: (Int, Int)) in {res})",
                        self.k
                    );
                }
                if probe_kind == 3 && self.rng.pct(35) {
                    let x = self.fresh("nx");
                    return format!(
                        "(case (error \"nt_{}\" :: FNT) of FNT {x} -> {res})",
                        self.k
                    );
                }
                let pt = match probe_kind {
                    0 => Ty::Int,
                    1 => Ty::Bool,
                    2 => Ty::Pair(Box::new(Ty::Int), Box::new(Ty::Int)),
                    _ => Ty::Newtype,
                };
                let p = self.gen_expr(&pt, env, depth - 1);
                format!("(({p}) `seq` ({res}))")
            }
            _ => self.gen_type_specific(t, env, depth),
        }
    }

    fn gen_let(&mut self, t: &Ty, env: &[(String, Ty)], depth: u8) -> String {
        match self.rng.range_usize(0, 3) {
            0 => {
                let mut nenv = env.to_vec();
                let mut binds = Vec::new();
                let count = self.rng.range_usize(1, 2);
                for _ in 0..count {
                    let bt = self.rand_type(1);
                    let x = self.fresh("x");
                    let bang = if self.rng.pct(30) { "!" } else { "" };
                    let rhs = self.gen_expr(&bt, &nenv, depth - 1);
                    binds.push(format!("{bang}{x} = {rhs}"));
                    nenv.push((x, bt));
                }
                let body = self.gen_expr(t, &nenv, depth - 1);
                format!("(let {{ {} }} in {body})", binds.join("; "))
            }
            1 => {
                let t1 = self.rand_base_type();
                let t2 = self.rand_base_type();
                let (a, b) = (self.fresh("pa"), self.fresh("pb"));
                let tilde = if self.rng.pct(50) { "~" } else { "" };
                let rhs = self.gen_expr(
                    &Ty::Pair(Box::new(t1.clone()), Box::new(t2.clone())),
                    env,
                    depth - 1,
                );
                let mut nenv = env.to_vec();
                nenv.push((a.clone(), t1));
                nenv.push((b.clone(), t2));
                let body = self.gen_expr(t, &nenv, depth - 1);
                format!("(let {tilde}({a}, {b}) = {rhs} in {body})")
            }
            2 => {
                let pid = self.fresh("pid");
                let e = self.gen_expr(t, env, depth - 1);
                format!("(let {pid} z = z in {pid} ({e}))")
            }
            _ => {
                let go = self.fresh("go");
                let (n, acc, res) = (self.fresh("n"), self.fresh("acc"), self.fresh("res"));
                let fuel = self.rng.range_i64(0, 6);
                let step = self.rng.range_i64(1, 5);
                let init = self.gen_expr(&Ty::Int, env, depth - 1);
                let mut nenv = env.to_vec();
                nenv.push((res.clone(), Ty::Int));
                let body = self.gen_expr(t, &nenv, depth - 1);
                format!(
                    "(let {{ {go} {n} {acc} | {n} <= (0 :: Int) = {acc} \
                     | otherwise = {go} ({n} - 1) ({acc} + {n} * {step}); \
                     {res} = {go} ({fuel} :: Int) ({init}) }} in {body})"
                )
            }
        }
    }

    fn gen_case(&mut self, t: &Ty, env: &[(String, Ty)], depth: u8) -> String {
        let d = depth - 1;
        match self.rng.range_usize(0, 7) {
            0 => {
                // Maybe
                let inner = self.rand_base_type();
                let s = self.gen_expr(&Ty::Maybe(Box::new(inner.clone())), env, d);
                let x = self.fresh("m");
                let e1 = self.gen_expr(t, env, d);
                let mut nenv = env.to_vec();
                nenv.push((x.clone(), inner));
                let e2 = self.gen_expr(t, &nenv, d);
                if self.rng.pct(40) {
                    format!("((\\case {{ Nothing -> {e1}; Just {x} -> {e2} }}) ({s}))")
                } else {
                    format!("(case {s} of {{ Nothing -> {e1}; Just {x} -> {e2} }})")
                }
            }
            1 => {
                // Either
                let tl = self.rand_base_type();
                let tr = self.rand_base_type();
                let s = self.gen_expr(
                    &Ty::Either(Box::new(tl.clone()), Box::new(tr.clone())),
                    env,
                    d,
                );
                let (a, b) = (self.fresh("el"), self.fresh("er"));
                let mut env1 = env.to_vec();
                env1.push((a.clone(), tl));
                let mut env2 = env.to_vec();
                env2.push((b.clone(), tr));
                let e1 = self.gen_expr(t, &env1, d);
                let e2 = self.gen_expr(t, &env2, d);
                format!("(case {s} of {{ Left {a} -> {e1}; Right {b} -> {e2} }})")
            }
            2 => {
                // List
                let elem = self.rand_base_type();
                let lt = Ty::List(Box::new(elem.clone()));
                let s = self.gen_expr(&lt, env, d);
                let (x, y, xs) = (self.fresh("h"), self.fresh("h2"), self.fresh("tl"));
                let e0 = self.gen_expr(t, env, d);
                let mut env1 = env.to_vec();
                env1.push((x.clone(), elem.clone()));
                let e1 = self.gen_expr(t, &env1, d);
                let mut env2 = env1;
                env2.push((y.clone(), elem));
                env2.push((xs.clone(), lt));
                let e2 = self.gen_expr(t, &env2, d);
                format!("(case {s} of {{ [] -> {e0}; [{x}] -> {e1}; ({x}:{y}:{xs}) -> {e2} }})")
            }
            3 => {
                // Pair with @ as-pattern and optional lazy ~
                let t1 = self.rand_base_type();
                let t2 = self.rand_base_type();
                let pt = Ty::Pair(Box::new(t1.clone()), Box::new(t2.clone()));
                let s = self.gen_expr(&pt, env, d);
                let (a, b, p) = (self.fresh("f"), self.fresh("s"), self.fresh("as"));
                let inner_pat = if self.rng.pct(35) {
                    format!("(~({a}, {b}))")
                } else {
                    format!("({a}, {b})")
                };
                let mut nenv = env.to_vec();
                nenv.push((a, t1));
                nenv.push((b, t2));
                nenv.push((p.clone(), pt));
                let e = self.gen_expr(t, &nenv, d);
                format!("(case {s} of {{ {p}@{inner_pat} -> {e} }})")
            }
            4 => {
                // FADT
                let s = self.gen_expr(&Ty::Adt, env, d);
                let (x, b, m, l, r) = (
                    self.fresh("ta"),
                    self.fresh("tb"),
                    self.fresh("tm"),
                    self.fresh("tl"),
                    self.fresh("tr"),
                );
                let mut env1 = env.to_vec();
                env1.push((x.clone(), Ty::Int));
                let e1 = self.gen_expr(t, &env1, d);
                let mut env2 = env.to_vec();
                env2.push((b.clone(), Ty::Bool));
                env2.push((m.clone(), Ty::Int));
                let e2 = self.gen_expr(t, &env2, d);
                let mut env3 = env.to_vec();
                env3.push((l.clone(), Ty::Adt));
                env3.push((r.clone(), Ty::Adt));
                let e3 = self.gen_expr(t, &env3, d);
                let e4 = self.gen_expr(t, env, d);
                format!(
                    "(case {s} of {{ FTA !{x} -> {e1}; FTB {b} (Just {m}) -> {e2}; \
                     FTC {l} {r} -> {e3}; _ -> {e4} }})"
                )
            }
            5 => {
                // FRec out-of-order pattern + pattern guard
                let s = self.gen_expr(&Ty::Rec, env, d);
                let (a, c, g) = (self.fresh("ra"), self.fresh("rc"), self.fresh("rg"));
                let mut env1 = env.to_vec();
                env1.push((a.clone(), Ty::Int));
                env1.push((c.clone(), Ty::Int));
                let e1 = self.gen_expr(t, &env1, d);
                let mut env2 = env.to_vec();
                env2.push((a.clone(), Ty::Int));
                let e2 = self.gen_expr(t, &env2, d);
                format!(
                    "(case {s} of {{ FRec {{ rfC = {c}, rfB = True, rfA = {a} }} \
                     | let {g} = {a} + {c}, {g} > 0 -> {e1}; FRec {{ rfA = {a} }} -> {e2} }})"
                )
            }
            6 => {
                // ViewPatterns
                let s = self.gen_expr(&Ty::Int, env, d);
                let (q, r) = (self.fresh("vq"), self.fresh("vr"));
                let mut nenv = env.to_vec();
                nenv.push((q.clone(), Ty::Int));
                nenv.push((r.clone(), Ty::Int));
                let e1 = self.gen_expr(t, &nenv, d);
                let e2 = self.gen_expr(t, &nenv, d);
                format!(
                    "(case {s} of {{ (viewI_{} -> (0, {r})) -> let {q} = 0 :: Int in {e1}; \
                     (viewI_{} -> ({q}, {r})) -> {e2} }})",
                    self.k, self.k
                )
            }
            _ => {
                // Int literal + guard
                let s = self.gen_expr(&Ty::Int, env, d);
                let ks = self.rng.sample_unique(&[-4i64, -3, -2, -1, 0, 1, 2, 3, 4, 5], 2);
                let (k1, k2) = (ks[0], ks[1]);
                let x = self.fresh("ni");
                let e1 = self.gen_expr(t, env, d);
                let e2 = self.gen_expr(t, env, d);
                let mut nenv = env.to_vec();
                nenv.push((x.clone(), Ty::Int));
                let e3 = self.gen_expr(t, &nenv, d);
                let e4 = self.gen_expr(t, &nenv, d);
                format!(
                    "(case {s} of {{ {} -> {e1}; {} -> {e2}; {x} | {x} > 0 -> {e3} | otherwise -> {e4} }})",
                    hs_int(k1),
                    hs_int(k2)
                )
            }
        }
    }

    fn gen_type_specific(&mut self, t: &Ty, env: &[(String, Ty)], depth: u8) -> String {
        let d = depth - 1;
        match t {
            Ty::Int => match self.rng.range_usize(0, 15) {
                0 => {
                    let sym = *self.rng.choose(&["+", "-", "*"]);
                    format!(
                        "({} {sym} {})",
                        self.gen_expr(&Ty::Int, env, d),
                        self.gen_expr(&Ty::Int, env, d)
                    )
                }
                1 => {
                    let sym = *self.rng.choose(&["div", "mod", "quot", "rem"]);
                    let a = self.gen_expr(&Ty::Int, env, d);
                    let b = self.gen_expr(&Ty::Int, env, d);
                    if self.rng.pct(85) {
                        let v = self.fresh("dv");
                        format!("(let {v} = {b} in if {v} == 0 || {v} == (-1) then {a} else ({a}) `{sym}` {v})")
                    } else {
                        format!("(({a}) `{sym}` ({b}))")
                    }
                }
                2 => {
                    let f = *self.rng.choose(&["negate", "abs", "signum"]);
                    format!("({f} ({}))", self.gen_expr(&Ty::Int, env, d))
                }
                3 => {
                    let bop = *self.rng.choose(&["(.&.)", "(.|.)", "xor", "shiftL", "shiftR"]);
                    let a = self.gen_expr(&Ty::Int, env, d);
                    if bop == "shiftL" || bop == "shiftR" {
                        let sh = self.rng.range_i64(0, 12);
                        format!("({bop} ({a}) {sh})")
                    } else {
                        format!("({bop} ({a}) ({}))", self.gen_expr(&Ty::Int, env, d))
                    }
                }
                4 => {
                    let xs = self.gen_expr(&Ty::List(Box::new(Ty::Int)), env, d);
                    match self.rng.range_usize(0, 2) {
                        0 => format!("(length ({xs}))"),
                        1 => format!("(sum ({xs}))"),
                        _ => format!("(foldl' (+) 0 ({xs}))"),
                    }
                }
                5 => format!("(ord ({}))", self.gen_expr(&Ty::Char, env, d)),
                6 => {
                    let sel = *self.rng.choose(&["rfA", "rfC"]);
                    format!("({sel} ({}))", self.gen_expr(&Ty::Rec, env, d))
                }
                7 => {
                    let x = self.fresh("un");
                    format!("(case {} of FNT {x} -> {x})", self.gen_expr(&Ty::Newtype, env, d))
                }
                8 => format!("(evalFADT ({}))", self.gen_expr(&Ty::Adt, env, d)),
                9 => format!(
                    "(fromInteger (({}) `mod` 100003) :: Int)",
                    self.gen_expr(&Ty::Integer, env, d)
                ),
                10 => {
                    // 10-constructor ADT (>7 pointer-tag boundary)
                    format!("(evalFBig (mkFBig ({})))", self.gen_expr(&Ty::Int, env, d))
                }
                11 => {
                    // Unboxed tuple (# Int, Int, Int #) and unboxed sum (# Int | Bool | Char #)
                    let x = self.gen_expr(&Ty::Int, env, d);
                    if self.rng.pct(50) {
                        let (a, b, c) = (self.fresh("ua"), self.fresh("ub"), self.fresh("uc"));
                        format!("(case ubPair3 ({x}) of (# {a}, {b}, {c} #) -> {a} + {b} - {c})")
                    } else {
                        let (v, bv, cv) = (self.fresh("si"), self.fresh("sb"), self.fresh("sc"));
                        format!(
                            "(case ubSum3 ({x}) of {{ (# {v} | | #) -> {v}; (# | {bv} | #) -> if {bv} then 11 else -11; (# | | {cv} #) -> ord {cv} }})"
                        )
                    }
                }
                12 => {
                    // Sized Int8/Int16/Int32/Word8/Word16/Word32/Word64 + bit intrinsics
                    let x = self.gen_expr(&Ty::Int, env, d);
                    match self.rng.range_usize(0, 5) {
                        0 => format!("(fromIntegral ((fromIntegral ({x}) :: Int8) * 7 + 3) :: Int)"),
                        1 => format!("(fromIntegral (byteSwap16 (fromIntegral ({x}) :: Word16)) :: Int)"),
                        2 => format!("(fromIntegral ((fromIntegral ({x}) :: Int16) - (fromIntegral (popCount (fromIntegral ({x}) :: Word32)) :: Int16)) :: Int)"),
                        3 => format!("(fromIntegral (byteSwap32 (rotateR (fromIntegral ({x}) :: Word32) 5)) :: Int)"),
                        4 => format!("(countLeadingZeros (fromIntegral ({x}) :: Word64) + countTrailingZeros ((fromIntegral ({x}) :: Word64) .|. 1))"),
                        _ => format!("(fromIntegral ((fromIntegral ({x}) :: Int32) + fromIntegral (rotateL (fromIntegral ({x}) :: Word8) 3)) :: Int)"),
                    }
                }
                13 => {
                    // Pure ST + STRef mutation
                    let a = self.gen_expr(&Ty::Int, env, d);
                    let b = self.gen_expr(&Ty::Int, env, d);
                    let r = self.fresh("sr");
                    let v = self.fresh("sv");
                    format!(
                        "(runST (do {{ {r} <- newSTRef ({a}); modifySTRef' {r} (\\{v} -> {v} * 3 + ({b})); readSTRef {r} }}))"
                    )
                }
                14 => {
                    // Natural arithmetic
                    let a = self.gen_expr(&Ty::Int, env, d);
                    let b = self.gen_expr(&Ty::Int, env, d);
                    let na = self.fresh("na");
                    let nb = self.fresh("nb");
                    format!(
                        "(let {{ {na} = fromIntegral (abs (({a}) `rem` 10000) + 1) :: Natural; {nb} = fromIntegral (abs (({b}) `rem` 1000) + 1) :: Natural }} in fromIntegral (({na} * {nb} + {na}) `quot` ({nb} + 1)) :: Int)"
                    )
                }
                _ => {
                    let xs = self.gen_expr(&Ty::List(Box::new(Ty::Int)), env, d);
                    let acc = self.gen_expr(&Ty::Int, env, d);
                    let (a, b) = (self.fresh("fa"), self.fresh("fb"));
                    format!("(foldr (\\{a} {b} -> {a} - {b}) ({acc}) ({xs}))")
                }
            },
            Ty::Integer => match self.rng.range_usize(0, 5) {
                0 => {
                    let sym = *self.rng.choose(&["+", "-", "*"]);
                    format!(
                        "({} {sym} {})",
                        self.gen_expr(&Ty::Integer, env, d),
                        self.gen_expr(&Ty::Integer, env, d)
                    )
                }
                1 => {
                    let sym = *self.rng.choose(&["div", "mod", "quot", "rem", "gcd"]);
                    let a = self.gen_expr(&Ty::Integer, env, d);
                    let b = self.gen_expr(&Ty::Integer, env, d);
                    if sym == "gcd" {
                        format!("(gcd ({a}) ({b}))")
                    } else {
                        let v = self.fresh("idv");
                        format!("(let {v} = {b} in if {v} == 0 then {a} else ({a}) `{sym}` {v})")
                    }
                }
                2 => {
                    let a = self.gen_expr(&Ty::Integer, env, d);
                    let e = self.rng.range_i64(0, 5);
                    format!("((({a}) `rem` 1000003) ^ ({e} :: Int))")
                }
                3 => {
                    let bop = *self.rng.choose(&["(.&.)", "(.|.)", "xor", "shiftL", "shiftR"]);
                    let a = self.gen_expr(&Ty::Integer, env, d);
                    if bop == "shiftL" || bop == "shiftR" {
                        let sh = self.rng.range_i64(0, 70);
                        format!("({bop} ({a}) {sh})")
                    } else {
                        format!("({bop} ({a}) ({}))", self.gen_expr(&Ty::Integer, env, d))
                    }
                }
                4 => format!("(toInteger ({}))", self.gen_expr(&Ty::Int, env, d)),
                _ => {
                    let f = *self.rng.choose(&["negate", "abs", "signum"]);
                    format!("({f} ({}))", self.gen_expr(&Ty::Integer, env, d))
                }
            },
            Ty::Word => {
                let op = *self.rng.choose(&["+", "-", "*", ".&.", ".|.", "xor", "shift", "swap"]);
                let a = self.gen_expr(&Ty::Word, env, d);
                if op == "shift" {
                    let sh = self.rng.range_i64(0, 15);
                    let f = *self.rng.choose(&["shiftL", "shiftR", "rotateL", "rotateR"]);
                    format!("({f} ({a}) {sh})")
                } else if op == "swap" {
                    format!("(fromIntegral (byteSwap64 (fromIntegral ({a}) :: Word64)) :: Word)")
                } else if op == "xor" {
                    format!("(xor ({a}) ({}))", self.gen_expr(&Ty::Word, env, d))
                } else {
                    format!("(({a}) {op} ({}))", self.gen_expr(&Ty::Word, env, d))
                }
            }
            Ty::Bool => match self.rng.range_usize(0, 5) {
                0 => {
                    let ct = self
                        .rng
                        .choose(&[
                            Ty::Int,
                            Ty::Integer,
                            Ty::Word,
                            Ty::Char,
                            Ty::Bool,
                            Ty::Adt,
                            Ty::Rec,
                        ])
                        .clone();
                    let rel = *self.rng.choose(&["==", "/=", "<", "<=", ">", ">="]);
                    format!(
                        "(({}) {rel} ({}))",
                        self.gen_expr(&ct, env, d),
                        self.gen_expr(&ct, env, d)
                    )
                }
                1 => {
                    let sym = *self.rng.choose(&["&&", "||"]);
                    format!(
                        "(({}) {sym} ({}))",
                        self.gen_expr(&Ty::Bool, env, d),
                        self.gen_expr(&Ty::Bool, env, d)
                    )
                }
                2 => format!("(not ({}))", self.gen_expr(&Ty::Bool, env, d)),
                3 => format!("(rfB ({}))", self.gen_expr(&Ty::Rec, env, d)),
                4 => {
                    let f = *self.rng.choose(&["isNaN", "isInfinite", "isNegativeZero"]);
                    format!("({f} ({}))", self.gen_expr(&Ty::Double, env, d))
                }
                _ => format!("(null ({}))", self.gen_expr(&Ty::List(Box::new(Ty::Int)), env, d)),
            },
            Ty::Char => {
                if self.rng.pct(50) {
                    format!("(toUpper ({}))", self.gen_expr(&Ty::Char, env, d))
                } else {
                    format!("(chr (65 + (abs ({}) `mod` 26)))", self.gen_expr(&Ty::Int, env, d))
                }
            }
            Ty::Double => match self.rng.range_usize(0, 5) {
                0..=2 => {
                    let op = *self.rng.choose(&["+", "-", "*"]);
                    format!(
                        "(({}) {op} ({}))",
                        self.gen_expr(&Ty::Double, env, d),
                        self.gen_expr(&Ty::Double, env, d)
                    )
                }
                3 => format!("(fromIntegral ({}) :: Double)", self.gen_expr(&Ty::Int, env, d)),
                _ => {
                    let op = *self.rng.choose(&["negate", "abs"]);
                    format!("({op} ({}))", self.gen_expr(&Ty::Double, env, d))
                }
            },
            Ty::Maybe(inner) => match self.rng.range_usize(0, 3) {
                0 => format!("(Nothing :: {})", t.hs()),
                1 => format!("(Just ({}))", self.gen_expr(inner, env, d)),
                2 => {
                    let src_t = self.rand_base_type();
                    let x = self.fresh("fm");
                    let mut nenv = env.to_vec();
                    nenv.push((x.clone(), src_t.clone()));
                    let body = self.gen_expr(inner, &nenv, d);
                    let m = self.gen_expr(&Ty::Maybe(Box::new(src_t)), env, d);
                    format!("(fmap (\\{x} -> {body}) ({m}))")
                }
                _ => {
                    let x = self.fresh("dm");
                    let t1 = self.rand_base_type();
                    let m1 = self.gen_expr(&Ty::Maybe(Box::new(t1.clone())), env, d);
                    let mut nenv = env.to_vec();
                    nenv.push((x.clone(), t1));
                    let res = self.gen_expr(inner, &nenv, d);
                    format!("(do {{ {x} <- {m1}; pure ({res}) }})")
                }
            },
            Ty::Either(tl, tr) => {
                if self.rng.pct(40) {
                    format!("(Left ({}) :: {})", self.gen_expr(tl, env, d), t.hs())
                } else if self.rng.pct(50) {
                    format!("(Right ({}) :: {})", self.gen_expr(tr, env, d), t.hs())
                } else {
                    let x = self.fresh("de");
                    let m1 = self.gen_expr(&Ty::Either(tl.clone(), Box::new(Ty::Int)), env, d);
                    let mut nenv = env.to_vec();
                    nenv.push((x.clone(), Ty::Int));
                    let res = self.gen_expr(tr, &nenv, d);
                    format!("(do {{ {x} <- {m1}; pure ({res}) }})")
                }
            }
            Ty::Pair(a, b) => {
                if self.rng.pct(25) {
                    format!(
                        "((, {}) ({}))",
                        self.gen_expr(b, env, d),
                        self.gen_expr(a, env, d)
                    )
                } else {
                    format!("({}, {})", self.gen_expr(a, env, d), self.gen_expr(b, env, d))
                }
            }
            Ty::List(elem) => match self.rng.range_usize(0, 6) {
                0 => {
                    let n = self.rng.range_usize(0, 3);
                    if n == 0 {
                        format!("([] :: {})", t.hs())
                    } else {
                        let elems: Vec<String> =
                            (0..n).map(|_| self.gen_expr(elem, env, d)).collect();
                        format!("[{}]", elems.join(", "))
                    }
                }
                1 => format!(
                    "(({}) : ({}))",
                    self.gen_expr(elem, env, d),
                    self.gen_expr(t, env, d)
                ),
                2 => format!(
                    "(take 6 (({}) ++ ({})))",
                    self.gen_expr(t, env, d),
                    self.gen_expr(t, env, d)
                ),
                3 => {
                    let src_t = self.rand_base_type();
                    let x = self.fresh("mp");
                    let mut nenv = env.to_vec();
                    nenv.push((x.clone(), src_t.clone()));
                    let body = self.gen_expr(elem, &nenv, d);
                    let xs = self.gen_expr(&Ty::List(Box::new(src_t)), env, d);
                    format!("(map (\\{x} -> {body}) (take 4 ({xs})))")
                }
                4 => {
                    let x = self.fresh("fl");
                    let mut nenv = env.to_vec();
                    nenv.push((x.clone(), elem.as_ref().clone()));
                    let pred = self.gen_expr(&Ty::Bool, &nenv, d);
                    let xs = self.gen_expr(t, env, d);
                    format!("(filter (\\{x} -> {pred}) (take 5 ({xs})))")
                }
                5 => {
                    let x = self.fresh("lc");
                    let xs = self.gen_expr(&Ty::List(Box::new(Ty::Int)), env, d);
                    let mut nenv = env.to_vec();
                    nenv.push((x.clone(), Ty::Int));
                    let pred = self.gen_expr(&Ty::Bool, &nenv, d);
                    let body = self.gen_expr(elem, &nenv, d);
                    format!("[{body} | {x} <- take 4 ({xs}), {pred}]")
                }
                _ => {
                    let xs = self.gen_expr(t, env, d);
                    if elem.is_eq_ord() {
                        format!("(sort (take 5 ({xs})))")
                    } else {
                        format!("(reverse (take 5 ({xs})))")
                    }
                }
            },
            Ty::Adt => match self.rng.range_usize(0, 2) {
                0 => format!("(FTA ({}))", self.gen_expr(&Ty::Int, env, d)),
                1 => format!(
                    "(FTB ({}) ({}))",
                    self.gen_expr(&Ty::Bool, env, d),
                    self.gen_expr(&Ty::Maybe(Box::new(Ty::Int)), env, d)
                ),
                _ => format!(
                    "(FTC ({}) ({}))",
                    self.gen_expr(&Ty::Adt, env, d),
                    self.gen_expr(&Ty::Adt, env, d)
                ),
            },
            Ty::Rec => {
                if self.rng.pct(45) {
                    let base = self.gen_expr(&Ty::Rec, env, d);
                    let upd = match self.rng.range_usize(0, 2) {
                        0 => format!("rfA = {}", self.gen_expr(&Ty::Int, env, d)),
                        1 => format!("rfB = {}", self.gen_expr(&Ty::Bool, env, d)),
                        _ => format!(
                            "rfC = {}, rfA = {}",
                            self.gen_expr(&Ty::Int, env, d),
                            self.gen_expr(&Ty::Int, env, d)
                        ),
                    };
                    format!("(({base}) {{ {upd} }})")
                } else if self.rng.pct(35) {
                    let a = self.gen_expr(&Ty::Int, env, d);
                    let b = self.gen_expr(&Ty::Bool, env, d);
                    let c = self.gen_expr(&Ty::Int, env, d);
                    let ta = self.fresh("rfa");
                    let tb = self.fresh("rfb");
                    let tc = self.fresh("rfc");
                    format!(
                        "(let {{ {ta} = {a}; {tb} = {b}; {tc} = {c} }} in let {{ rfA = {ta}; rfB = {tb}; rfC = {tc} }} in FRec {{..}})"
                    )
                } else {
                    let fields = vec![
                        format!("rfA = {}", self.gen_expr(&Ty::Int, env, d)),
                        format!("rfB = {}", self.gen_expr(&Ty::Bool, env, d)),
                        format!("rfC = {}", self.gen_expr(&Ty::Int, env, d)),
                    ];
                    let perm = self.rng.sample_unique(&fields, 3);
                    format!("(FRec {{ {} }})", perm.join(", "))
                }
            }
            Ty::Newtype => format!("(FNT ({}))", self.gen_expr(&Ty::Int, env, d)),
            Ty::Fun(_, _) => self.gen_literal(t),
        }
    }

    fn generate(mut self) -> TypedCase {
        self.build_helpers();
        let t1 = self.rand_type(1);
        let t2 = self.rand_type(1);
        let env = self.top_env.clone();
        let e1 = self.gen_expr(&t1, &env, 3);
        let e2 = self.gen_expr(&t2, &env, 2);
        TypedCase {
            case_id: self.k,
            decls: self.decls.join("\n"),
            expr: format!("({e1}, {e2})"),
            expr_type: Ty::Pair(Box::new(t1), Box::new(t2)),
        }
    }
}

pub fn gen_typed_case(seed: u64, case_id: u64) -> TypedCase {
    TypedGen::new(seed, case_id).generate()
}

pub fn render_typed_batch(cases: &[TypedCase], seed: u64) -> String {
    let ids: Vec<String> = cases.iter().map(|c| c.case_id.to_string()).collect();
    let mut out = String::with_capacity(2048 + cases.len() * 1024);
    let _ = writeln!(out, "-- hsfuzz run batch seed={seed} cases=[{}]", ids.join(","));
    out.push_str(TYPED_HEADER);
    for c in cases {
        let _ = writeln!(out, "-- case {}", c.case_id);
        out.push_str(&c.decls);
        out.push('\n');
        let _ = writeln!(out, "case_{} :: {}", c.case_id, c.expr_type.hs());
        let _ = writeln!(out, "case_{} = {}\n", c.case_id, c.expr);
    }
    out.push_str("main :: IO ()\nmain = do\n");
    for c in cases {
        let _ = writeln!(out, "  s_{} <- safeShow case_{}", c.case_id, c.case_id);
        let _ = writeln!(out, "  putStrLn (\"C{}:\" ++ s_{})", c.case_id, c.case_id);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn typed_generation_is_deterministic() {
        let a = render_typed_batch(&[gen_typed_case(7, 42)], 7);
        let b = render_typed_batch(&[gen_typed_case(7, 42)], 7);
        assert_eq!(a, b);
        assert!(a.contains("case_42 ::"));
        assert!(a.contains("putStrLn (\"C42:\""));
    }

    #[test]
    fn generated_guards_are_indented() {
        let mut saw_guard = false;
        for id in 0..100 {
            let c = gen_typed_case(1, id);
            for line in c.decls.lines() {
                assert!(
                    !line.starts_with('|'),
                    "unindented guard line in case {id}: {line}"
                );
                if line.starts_with("  | ") {
                    saw_guard = true;
                }
            }
        }
        assert!(saw_guard);
    }
}
