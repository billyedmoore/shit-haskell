{-# LANGUAGE RankNTypes #-}
-- Regression test for left and right operator sections with rank-N parameters
-- (Agda `(stGeneralizedVars `setTCLens`)` pattern).
module Main where

import Data.Functor.Identity (Identity (..))

type Lens' s a = forall f. Functor f => (a -> f a) -> s -> f s

data TCState = TCState
  { stGeneralizedVars :: Bool
  , stCounter :: Int
  }
  deriving (Eq, Show)

stGenLens :: Lens' TCState Bool
stGenLens f s = fmap (\b -> s { stGeneralizedVars = b }) (f (stGeneralizedVars s))

stCountLens :: Lens' TCState Int
stCountLens f s = fmap (\n -> s { stCounter = n }) (f (stCounter s))

setTCLens :: Lens' s a -> a -> s -> s
setTCLens l a s = runIdentity (l (\_ -> Identity a) s)

setTCLensFlip :: a -> Lens' s a -> s -> s
setTCLensFlip a l s = setTCLens l a s

enableGen :: TCState -> TCState
enableGen = (stGenLens `setTCLens`) True

setCountSec :: Int -> TCState -> TCState
setCountSec = (stCountLens `setTCLens`)

disableGen :: TCState -> TCState
disableGen = (`setTCLensFlip` stGenLens) False

setCountRight :: Int -> TCState -> TCState
setCountRight = (`setTCLensFlip` stCountLens)

applyWith :: a -> (a -> TCState -> TCState) -> TCState -> TCState
applyWith x f = f x

inferredLeft = (stCountLens `setTCLens`)
inferredRight = (`setTCLensFlip` stCountLens)

main :: IO ()
main = do
  let s0 = TCState False 0
  print (enableGen s0)
  print (setCountSec 7 s0)
  print (disableGen (enableGen s0))
  print (setCountRight 9 s0)
  print (applyWith True (stGenLens `setTCLens`) s0)
  print (applyWith 42 (`setTCLensFlip` stCountLens) s0)
  print (inferredLeft 11 s0)
  print (inferredRight 22 s0)
