module TransitiveA (useATransitive) where

import Base (Box, Tag (..))
import UseA ()

-- Does not import OrphanA directly; sees OrphanA's instance transitively through UseA
-- and must not see sibling OrphanB's conflicting instance.
useATransitive :: Box -> Int
useATransitive = tag
