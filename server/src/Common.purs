module Common where

import Prelude

import Effect (Effect)
import Effect.Now as Now
import Data.DateTime.Instant (unInstant)
import Data.Show (class Show)
import Data.Eq (class Eq)
import Data.Ord (class Ord)
import Data.Int (ceil)
import Data.Maybe (Maybe(..))
import Ip as Ip


data IpPrivacy
  = ClearIp
  | TorIp
derive instance Eq IpPrivacy
derive instance Ord IpPrivacy

instance Show IpPrivacy where
  show ClearIp = "Clearnet"
  show TorIp = "TOR"

class Default a where
  def :: a


type Millisec = Number

type Sec = Int


millisecToSec :: Millisec -> Sec
millisecToSec = ceil <<< (_ / 1000.0)


timeNow :: Effect Millisec
timeNow = do
  t <- Now.now
  pure $ unInstant t


-- |Encrypted client id saved in cookies
newtype CookieClientId = CookieClientId String
derive instance Eq CookieClientId
derive instance Ord CookieClientId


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
type RetryAfter = Sec
