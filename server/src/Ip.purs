module Ip
( parse
, IPAddress
, fromByte4
, fromByte16
, toByteArray
, Byte4(..)
, Byte16(..)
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


foreign import toStringImpl :: IPAddress -> String


instance Show IPAddress where
  show = toStringImpl


foreign import eqIPAddressImpl :: IPAddress -> IPAddress -> Boolean

instance Eq IPAddress where
  eq = eqIPAddressImpl

foreign import compareIPAddressImpl :: IPAddress -> IPAddress -> Int

instance Ord IPAddress where
  compare a b =
    case compareIPAddressImpl a b of
      n | n < 0 -> LT
        | n > 0 -> GT
        | otherwise -> EQ


-- |Tuple of 4 bytes
data Byte4 = Byte4 Int Int Int Int


-- |Tuple of 16 bytes
data Byte16 =
  Byte16
    Int Int Int Int
    Int Int Int Int
    Int Int Int Int
    Int Int Int Int


foreign import fromByte4Impl :: Int -> Int -> Int -> Int -> IPAddress

foreign import fromByte16Impl
  :: Int -> Int -> Int -> Int
  -> Int -> Int -> Int -> Int
  -> Int -> Int -> Int -> Int
  -> Int -> Int -> Int -> Int
  -> IPAddress


fromByte4 :: Byte4 -> IPAddress
fromByte4 (Byte4 a b c d) = fromByte4Impl a b c d

fromByte16 :: Byte16 -> IPAddress
fromByte16
  (Byte16
    a b c d
    e f g h
    i j k l
    m n o p) =
      fromByte16Impl
        a b c d
        e f g h
        i j k l
        m n o p

foreign import toByteArrayImpl
  :: Fn3
     (Int -> Int -> Int -> Int -> Byte4)
     (Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
      -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
      -> Byte16)
     IPAddress
     (Either Byte4 Byte16)

toByteArray :: IPAddress -> Either Byte4 Byte16
toByteArray = runFn3 toByteArrayImpl Byte4 Byte16
