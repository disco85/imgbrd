module Conv
  ( class Conv
  , conv
  , conv'
  ) where


-- |Creates `b` from same (similar, the same) `a` but with a different structure
-- |(more, lesser detailed, oher representation, etc)
class Conv a b where
  conv :: a -> b

conv' :: forall @b a. Conv a b => a -> b
conv' = conv
