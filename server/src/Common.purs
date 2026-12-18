module Common where

import Prelude

import Effect (Effect)
import Effect.Now as Now
import Data.DateTime.Instant (unInstant)
import Data.Int (ceil, toNumber)
import Data.Maybe (Maybe(..))
import Data.Time.Duration (Seconds(..), Milliseconds(..))
import Ip as Ip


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
