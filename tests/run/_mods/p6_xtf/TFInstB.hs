{-# LANGUAGE TypeFamilies #-}
module TFInstB () where
import TFBase
type instance F Bool = [Int]
