{-# LANGUAGE TypeFamilies #-}

class C a where
  data D a

instance C Int where
  data D Bool = MkD

main :: IO ()
main = pure ()
