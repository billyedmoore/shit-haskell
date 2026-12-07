{-# LANGUAGE TypeFamilies #-}

class C a where
  data D a

instance C Int where
  type D Int = Bool

main :: IO ()
main = pure ()
