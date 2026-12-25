module UseA (useA) where

import Base (Box, Tag (..))
import OrphanA ()

useA :: Box -> Int
useA = tag
