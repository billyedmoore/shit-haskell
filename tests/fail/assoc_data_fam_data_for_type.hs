{-# LANGUAGE TypeFamilies #-}

class C a where
  type F a

instance C Int where
  data F Int = MkF

main :: IO ()
main = pure ()
