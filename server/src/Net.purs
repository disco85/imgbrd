module Net
  ( Port
  , mkPort
  , unsafePort
  ) where


import Prelude
import Data.Either (Either(..))
import Simple.JSON as JSON
import Conv as Conv


newtype Port = Port Int

derive newtype instance Show Port
derive newtype instance JSON.ReadForeign Port
derive newtype instance JSON.WriteForeign Port

mkPort :: Int -> Either String Port
mkPort n | n >= 1 && n <= 49151 = Right $ Port n
         | otherwise = Left $ "invalid port number (not 1..49151): " <> show n


unsafePort :: Int -> Port
unsafePort = Port


instance Conv.Conv Port Int where
  conv (Port n) = n
