{-# LANGUAGE Trustworthy, TemplateHaskell #-}
module TrustworthyQuoter (good) where
import Language.Haskell.TH
import Language.Haskell.TH.Quote

good :: QuasiQuoter
good = QuasiQuoter
  { quoteExp = \s -> stringE ("safe:" ++ s)
  , quotePat = undefined
  , quoteType = undefined
  , quoteDec = undefined
  }
