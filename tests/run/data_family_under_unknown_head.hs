{-# LANGUAGE TypeFamilies, MultiParamTypeClasses, FlexibleInstances #-}
-- A data family result under a partly applied unknown (`?t (?v ?a)` against
-- `StateT s Identity (Vec Int)`): vector's generateA in State (vector benchlib).
import Control.Monad.State

data family Vec a
newtype instance Vec Int = VI [Int]

class V v a where
  fromL :: [a] -> v a

instance V Vec Int where
  fromL = VI

genA :: (Applicative f, V v a) => Int -> (Int -> f a) -> f (v a)
genA n f = fromL <$> traverse f [1..n]

run :: s -> (() -> State s a) -> a
run s k = evalState (k ()) s

g1 :: Int -> Vec Int
g1 n = run 'x' $ \_ -> genA n (\i -> pure i)

main :: IO ()
main = case g1 3 of VI a -> print a
