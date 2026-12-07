{-# LANGUAGE TypeFamilies #-}

class C a where
  data D a

instance C Int where
  data D Int = MkD1 Int
  data D Int = MkD2 Char

main :: IO ()
main = pure ()
