{-# LANGUAGE TypeFamilies #-}
module BootA (A(..), N(..), C(..), TF, DF(..), runCycle) where
import BootB

data A = ALeaf Int | ANode B
newtype N = N Int

class C a where
  evalC :: a -> Int

type family TF a
type instance TF A = Int

data family DF a
data instance DF A = DFA Int

instance C A where
  evalC (ALeaf k) = k
  evalC (ANode b) = 1 + evalB b

runCycle :: A -> (Int, TF A, Int)
runCycle a =
  let DFA d = DFA (evalC a * 2)
  in (evalC a, evalC a + 10, d)
