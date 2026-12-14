module Ip
( parse
, IPAddress
) where

import Prelude
import Data.Either (Either (..))
import Data.Function.Uncurried (Fn3, runFn3)


foreign import data IPAddress :: Type


foreign import parseImpl :: Fn3
  (String -> Either String IPAddress)
  (IPAddress -> Either String IPAddress)
  String
  (Either String IPAddress)

parse :: String -> Either String IPAddress
parse = runFn3 parseImpl Left Right


foreign import toString :: IPAddress -> String


instance Show IPAddress where
  show = toString


foreign import eqIPAddress :: IPAddress -> IPAddress -> Boolean

instance Eq IPAddress where
  eq = eqIPAddress

foreign import compareIPAddress :: IPAddress -> IPAddress -> Int

instance Ord IPAddress where
  compare a b =
    case compareIPAddress a b of
      n | n < 0 -> LT
        | n > 0 -> GT
        | otherwise -> EQ

-- foreign import toString :: IPAddress -> String

-- foreign import isIPv4 :: IPAddress -> Boolean

-- foreign import isIPv6 :: IPAddress -> Boolean

-- foreign import matchesCIDR :: IPAddress -> String -> Boolean

-- foreign import isPrivate :: IPAddress -> Boolean
