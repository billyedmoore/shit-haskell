{-# LANGUAGE DataKinds, GADTs, KindSignatures, QualifiedDo #-}
module Main where

data State = Locked | Unlocked

newtype Ix (i :: State) (j :: State) a = Ix { runIx :: [String] -> ([String], a) }

(>>=) :: Ix i j a -> (a -> Ix j k b) -> Ix i k b
Ix f >>= g = Ix $ \s ->
  let (s1, a) = f s
  in runIx (g a) s1

(>>) :: Ix i j a -> Ix j k b -> Ix i k b
m >> n = m Main.>>= \_ -> n

pureIx :: a -> Ix i i a
pureIx x = Ix (\s -> (s, x))

unlock :: Ix 'Locked 'Unlocked ()
unlock = Ix (\s -> (s ++ ["unlock"], ()))

readSecret :: Ix 'Unlocked 'Unlocked Int
readSecret = Ix (\s -> (s ++ ["read"], 42))

lock :: Ix 'Unlocked 'Locked ()
lock = Ix (\s -> (s ++ ["lock"], ()))

session :: Ix 'Locked 'Locked Int
session = Main.do
  unlock
  v <- readSecret
  lock
  pureIx (v + 1)

main :: IO ()
main = print (runIx session [])
