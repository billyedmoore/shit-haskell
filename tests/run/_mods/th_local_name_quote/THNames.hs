{-# LANGUAGE TemplateHaskell #-}
module THNames where
import Language.Haskell.TH
pairs :: [Name] -> Q Exp
pairs nms = fmap ListE $ sequence [[| ($(stringE (nameBase nm)), $(varE nm)) |] | nm <- nms]
