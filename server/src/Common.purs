module Common where

import Prelude

import Effect (Effect)
import Effect.Now as Now
import Foreign as Foreign
import Data.DateTime.Instant (unInstant)
import Data.Int (ceil, toNumber)
import Data.Maybe (Maybe(..))
import Data.Map as Map
import Data.Tuple (Tuple(..))
import Data.Time.Duration (Seconds(..), Milliseconds(..))
-- import Data.Ord as Ord
import Pathy.Printer as Printer
import Pathy.Phantom as PathyPhantom
import Pathy (SandboxedPath)
import Node.Process as Process
import Node.Platform as Platform
import Simple.JSON as JSON
import Ip as Ip


-- TODO move it to separate module. Common - to Utils.Common
-- |Creates `b` from same (similar, the same) `a` but with a different structure
-- |(more, lesser detailed, oher representation, etc)
class ConvertibleThings a b where
  convertThing :: a -> b


-- |Short alias
ct :: forall a b. ConvertibleThings a b => a -> b
ct = convertThing


data IpPrivacy
  = ClearIp
  | TorIp
derive instance Eq IpPrivacy
derive instance Ord IpPrivacy

instance Show IpPrivacy where
  show ClearIp = "ClearIp"
  show TorIp = "TorIp"

class Default a where
  def :: a


millisecToSec :: Milliseconds -> Seconds
millisecToSec (Milliseconds num)
  = Seconds $ toNumber $ ceil $ num / 1000.0


timeNow :: Effect Milliseconds
timeNow = do
  t <- Now.now
  pure $ unInstant t


class Monad m <= MonadClock m where
  getCurrentTime :: m Milliseconds


-- |Encrypted client id saved in cookies
newtype CookieClientId = CookieClientId String
derive instance Eq CookieClientId
derive instance Ord CookieClientId
derive newtype instance Show CookieClientId


-- |Common client id optionally used identifier for cookies and always the IP
type ClientId =
  {
    idFromCookies :: Maybe CookieClientId
  , ipAddress     :: Ip.IPAddress
  , ipPrivacy     :: IpPrivacy
  }


-- |Mostly useful for tests
clearnetClientId :: Ip.IPAddress -> ClientId
clearnetClientId ip
  = { idFromCookies: Nothing
    , ipAddress: ip
    , ipPrivacy: ClearIp
    }


-- |When some HTTP request in rejected with HTTP 492, 503, the header 'Retry-After'
-- |tells a client when it can retry, it is in seconds >= 0, see more:
-- |https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Retry-After
type RetryAfter = Seconds  -- TODO switch to Data.Time.Duration (Seconds, Milliseconds, ...)


type JsonMapEntry k v =
  { key   :: k
  , value :: v
  }

newtype JsonMap k v = JsonMap (Array (JsonMapEntry k v))

derive newtype instance
  ( JSON.ReadForeign k
  , JSON.ReadForeign v
  ) => JSON.ReadForeign (JsonMap k v)

derive newtype instance
  ( JSON.WriteForeign k
  , JSON.WriteForeign v
  ) => JSON.WriteForeign (JsonMap k v)

instance Ord k => ConvertibleThings (JsonMap k v) (Map.Map k v) where
  convertThing (JsonMap jsonMap) = Map.fromFoldable
    $ map (\entry -> Tuple entry.key entry.value) jsonMap

instance ConvertibleThings (Map.Map k v) (JsonMap k v) where
  convertThing m
    = JsonMap
    $ map (\(Tuple k v) -> {key: k, value: v})
    $ Map.toUnfoldable m

-- instance readForeignMap ::
--   ( Ord k
--   , JSON.ReadForeign k
--   , JSON.ReadForeign v
--   ) => JSON.ReadForeign (Map.Map k v) where

--   readImpl f = do
--     jsonMap <- JSON.readImpl f
--     pure $ convertThing jsonMap

-- instance writeForeignMap ::
--   ( JSON.WriteForeign k
--   , JSON.WriteForeign v
--   ) => JSON.WriteForeign (Map.Map k v) where

--   writeImpl = JSON.writeImpl <<< convertThing

-- instance readForeignJsonMap ::
--   ( Ord k
--   , JSON.ReadForeign k
--   , JSON.ReadForeign v
--   ) => JSON.ReadForeign (JsonMap k v) where

--   readImpl foreignValue = do
--     (entries :: Array (JsonMapEntry k v)) <-
--       JSON.readImpl foreignValue
--     pure $ ct entries

-- instance writeForeignJsonMap ::
--   (JSON.WriteForeign k, JSON.WriteForeign v)
--    => JSON.WriteForeign (JsonMap k v) where

--   writeImpl (JsonMap m) = JSON.writeImpl $ ct m


newtype JsonMilliseconds = JsonMilliseconds Milliseconds -- TODO it!!

instance readForeignJsonMilliseconds ::
  JSON.ReadForeign JsonMilliseconds where
  readImpl value = do
    n <- JSON.readImpl value
    pure $ JsonMilliseconds $ Milliseconds n

instance writeForeignJsonMilliseconds ::
  JSON.WriteForeign JsonMilliseconds where
  writeImpl (JsonMilliseconds (Milliseconds n)) =
    Foreign.unsafeToForeign n


pathPrinter :: Printer.Printer
pathPrinter = do
  case Process.platform of
    Just Platform.Win32 -> Printer.windowsPrinter
    _ -> Printer.posixPrinter

showPath
  :: forall a b
  .  PathyPhantom.IsRelOrAbs a
  => PathyPhantom.IsDirOrFile b
  => SandboxedPath a b
  -> String
showPath = Printer.printPath pathPrinter
