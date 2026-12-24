{-# LANGUAGE Unsafe, TemplateHaskell #-}
module UnsafeQuoter (bad) where
import Language.Haskell.TH
import Language.Haskell.TH.Quote

bad :: QuasiQuoter
bad = QuasiQuoter
  { quoteExp = \_ -> runIO (ioError (userError "BOOM_RUNIO_EXECUTED")) >> stringE "bad"
  , quotePat = undefined
  , quoteType = undefined
  , quoteDec = undefined
  }
