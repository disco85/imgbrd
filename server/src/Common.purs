module Common where

import Prelude ((/), (<<<))
import Data.Eq (class Eq)
import Data.Ord (class Ord)
import Data.Int (ceil)
import Data.Maybe (Maybe)
import Ip as Ip


data IpType
  = UsualIp
  | TorIp
derive instance Eq IpType
derive instance Ord IpType

class Default a where
  def :: a


type Millisec = Number

type Sec = Int


millisecToSec :: Millisec -> Sec
millisecToSec = ceil <<< (_ / 1000.0)


-- |Encrypted client id saved in cookies
newtype CookieClientId = CookieClientId String
derive instance Eq CookieClientId
derive instance Ord CookieClientId


-- |Common client id optionally used identifier for cookies and always the IP
type ClientId =
  {
    idFromCookies :: Maybe CookieClientId
  , ipAddress     :: Ip.IPAddress
  , ipType        :: IpType
  }


-- |When some HTTP request in rejected with HTTP 492, 503, the header 'Retry-After'
-- |tells a client when it can retry, it is in seconds >= 0, see more:
-- |https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Retry-After
type RetryAfter = Sec
