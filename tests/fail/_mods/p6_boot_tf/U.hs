{-# LANGUAGE TypeFamilies #-}
module U (use) where
import {-# SOURCE #-} B
use :: F Int -> F Int
use x = x
