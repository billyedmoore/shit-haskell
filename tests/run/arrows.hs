{-# LANGUAGE Arrows #-}
{-# LANGUAGE TupleSections #-}

module Main where

import Control.Arrow
import Control.Category ((>>>))

-- 1. Basic proc + do + let + shadowing
arith :: Arrow a => a (Int, Int) Int
arith = proc (x, y) -> do
  a <- arr (+ 1) -< x
  let s = a + y
  x <- arr (* 2) -< s
  returnA -< x + y

-- 2. Higher-order arrow application (-<<) and flipped (>- / >>-)
applyTest :: ArrowApply a => a (Int, Int) Int
applyTest = proc (x, y) -> do
  f <- arr (\n -> arr (+ n)) -< x
  r1 <- f -<< y
  r2 <- r1 >- arr (* 3)
  r3 <- r2 >>- arr (+ x)
  returnA -< r3

-- 3. if + nested case + guards + where (mirrors Pandoc StyleReader / ContentReader)
classify :: (ArrowChoice a, ArrowApply a) => a (Bool, Maybe Int) String
classify = proc (flag, mx) -> do
  if flag
    then case mx of
      Just n | n > 10 -> do
        k <- arr (+ bonus) -<< n
        returnA -< "big:" ++ show k
        where bonus = 5
      Just n | Just d <- halfEven n -> do
        returnA -< "even:" ++ show d
      Just n -> returnA -< "small:" ++ show n
      Nothing -> returnA -< "none"
    else returnA -< "off"
  where
    halfEven k = if even k then Just (k `div` 2) else Nothing

-- 4. Stateful Kleisli arrow exercising bare statements, choice, and -<<
newtype State s a = State { runState :: s -> (a, s) }

instance Functor (State s) where
  fmap f (State g) = State (\s -> let (a, s') = g s in (f a, s'))

instance Applicative (State s) where
  pure a = State (\s -> (a, s))
  State ff <*> State fa = State (\s -> let (f, s1) = ff s; (a, s2) = fa s1 in (f a, s2))

instance Monad (State s) where
  State fa >>= k = State (\s -> let (a, s1) = fa s in runState (k a) s1)

getS :: Kleisli (State s) () s
getS = Kleisli (\() -> State (\s -> (s, s)))

putS :: Kleisli (State s) s ()
putS = Kleisli (\s -> State (\_ -> ((), s)))

incS :: Kleisli (State Int) Int ()
incS = Kleisli (\d -> State (\s -> ((), s + d)))

stateArrow :: Kleisli (State Int) (Either String Int) (Int, String)
stateArrow = proc inp -> do
  incS -< 10
  s0 <- getS -< ()
  case inp of
    Right n | n > 0 -> do
      incS -< n
      s1 <- getS -< ()
      arr (\tag -> (s1, tag)) -<< ("pos:" ++ show s0)
    Right n -> do
      putS -< s0 - n
      s1 <- getS -< ()
      returnA -< (s1, "nonpos")
    Left msg -> do
      returnA -< (s0, "err:" ++ msg)

-- 5. ArrowLoop (rec)
recTest :: ArrowLoop a => a Int (Int, [Int])
recTest = proc n -> do
  rec xs <- arr (\(k, x) -> k : take 4 x) -< (n, ys)
      ys <- arr (\(k, x) -> (k + 1) : take 4 x) -< (n, xs)
  returnA -< (n, take 5 xs)

-- 6. Banana brackets (ArrowPlus) and command lambda / application
choiceList :: Kleisli [] Int Int
choiceList = proc x -> (| (<+>) (arr (+ 1) -< x) (arr (* 10) -< x) |)

cmdLamTest :: Arrow a => a Int Int
cmdLamTest = proc x -> (\y -> arr uncurryPlus -< (x, y)) (x * 2)
  where uncurryPlus (a, b) = a + b

main :: IO ()
main = do
  print (arith (3, 5))
  print (applyTest (4, 6))
  mapM_ (putStrLn . classify)
    [ (True, Just 20)
    , (True, Just 8)
    , (True, Just 7)
    , (True, Nothing)
    , (False, Just 20)
    ]
  print (runState (runKleisli stateArrow (Right 5)) 1)
  print (runState (runKleisli stateArrow (Right (-3))) 1)
  print (runState (runKleisli stateArrow (Left "boom")) 1)
  print (recTest 1)
  print (runKleisli choiceList 7)
  print (cmdLamTest 5)
