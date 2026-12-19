module Conv
  ( class Conv
  , conv
  ) where


-- |Creates `b` from same (similar, the same) `a` but with a different structure
-- |(more, lesser detailed, oher representation, etc)
class Conv a b where
  conv :: a -> b
