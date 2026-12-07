{-# LANGUAGE TypeFamilies #-}

class C a where
  data D a

instance C [a] where
  data D [b] = MkD b

main :: IO ()
main = pure ()
