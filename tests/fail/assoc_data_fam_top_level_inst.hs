{-# LANGUAGE TypeFamilies #-}

class C a where
  data D a

data instance D Int = MkD Int

main :: IO ()
main = pure ()
