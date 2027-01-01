module Common where

import Prelude

import Effect (Effect)
import Effect.Now as Now
import Effect.Exception (error)
import Effect.Exception as Exception
import Effect.Class (liftEffect)
import Effect.Aff (Aff)
import Effect.Aff as Aff
import Foreign as Foreign
import Control.Alt ((<|>))
import Control.Monad.Error.Class
  (throwError, try, class MonadError, liftEither)
import Control.Monad.Except
  (ExceptT(..), runExceptT, except)
import Data.Bifunctor (lmap, bimap)
import Data.Either (Either(..), either)
import Data.DateTime.Instant (unInstant)
import Data.Int (ceil, toNumber)
import Data.Maybe (Maybe(..), maybe)
import Data.Map as Map
import Data.Newtype (class Newtype)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\), type (/\))
import Data.Time.Duration (Seconds(..), Milliseconds(..))
-- import Data.Ord as Ord
import Pathy.Printer as PathyPrinter
import Pathy.Phantom as PathyPhantom
import Pathy.Parser as PathyParser
import Pathy
  (Path, SandboxedPath, Abs, File, AbsFile, AnyFile
  ,AbsDir, RelFile, rootDir, (</>), sandbox)
import Node.Process as Process
import Node.Platform as Platform
import Simple.JSON as JSON
import Conv as Conv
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

instance Ord k => Conv.Conv (JsonMap k v) (Map.Map k v) where
  conv (JsonMap jsonMap) = Map.fromFoldable
    $ map (\entry -> Tuple entry.key entry.value) jsonMap

instance Conv.Conv (Map.Map k v) (JsonMap k v) where
  conv m
    = JsonMap
    $ map (\(Tuple k v) -> {key: k, value: v})
    $ Map.toUnfoldable m


-- |Wrapper to avoid "orphan instance errors" when I try to
-- |write an instanc of non-my type. So, I wrap it and it
-- |becomes "my"
newtype SomeJson a = SomeJson a
derive instance Newtype (SomeJson a) _

instance readForeignJsonMilliseconds ::
  JSON.ReadForeign (SomeJson Milliseconds) where
  readImpl value = do
    n <- JSON.readImpl value
    pure $ SomeJson $ Milliseconds n

instance writeForeignJsonMilliseconds ::
  JSON.WriteForeign (SomeJson Milliseconds) where
  writeImpl (SomeJson (Milliseconds n)) =
    Foreign.unsafeToForeign n

instance readForeignJsonAbsFile ::
  JSON.ReadForeign (SomeJson AbsFile) where
  readImpl value = do
    s <- JSON.readImpl value
    let mb =
          PathyParser.parseAbsFile PathyParser.posixParser s
    case mb of
      Nothing ->
        Foreign.fail
        $ Foreign.ForeignError
        $ "Cannot parse string as AbsFile: " <> s
      Just p -> pure $ SomeJson p

instance writeForeignJsonAbsFile ::
  JSON.WriteForeign (SomeJson AbsFile) where
  writeImpl (SomeJson p) =
    Foreign.unsafeToForeign $ showPath p

instance readForeignJsonAnyFile ::
  JSON.ReadForeign (SomeJson AnyFile) where
  readImpl value = do
    s <- JSON.readImpl value
    let mb =
          (Left <$> PathyParser.parseAbsFile
                      PathyParser.posixParser
                      s)
          <|>
          (Right <$> PathyParser.parseRelFile
                       PathyParser.posixParser
                       s)
    case mb of
      Nothing ->
        Foreign.fail
        $ Foreign.ForeignError
        $ "Cannot parse string as AnyFile: " <> s
      Just p -> pure $ SomeJson p


instance writeForeignJsonAnyFile ::
  JSON.WriteForeign (SomeJson AnyFile) where
  writeImpl (SomeJson p) =
    Foreign.unsafeToForeign $ either showPath showPath p


pathPrinter :: PathyPrinter.Printer
pathPrinter = do
  case Process.platform of
    Just Platform.Win32 -> PathyPrinter.windowsPrinter
    _ -> PathyPrinter.posixPrinter


class ShowPath f where
  showPath
    :: forall a b
     . PathyPhantom.IsRelOrAbs a
    => PathyPhantom.IsDirOrFile b
    => f a b
    -> String

instance ShowPath SandboxedPath where
  showPath = PathyPrinter.printPath pathPrinter

instance ShowPath Path where
  showPath = PathyPrinter.debugPrintPath pathPrinter


-- |Returns current working directory as `AbsDir`. If it cannot
-- |be obtained, it is treated as "system" error and is thrown !
getCwd :: Effect AbsDir
getCwd = do
  cwd <- Process.cwd
  maybe
    (throwError
     $ error
     $ "Cannot parse CWD as absolute directory: " <> cwd)
    pure
    (PathyParser.parseAbsDir PathyParser.posixParser
     -- Pathy requires directory paths to end with a separator:
     $ cwd <> "/")


-- |Path to cfg file
type AppResourcePath = SandboxedPath Abs File


-- |Exhibits, seizes and makes exceptions explicit as `Either` -
-- |actually it is universal `try`|`attempt`
class ExhibitExceptions m e where
  exhibitExceptions :: forall a. m a -> m (Either e a)

instance ExhibitExceptions Aff Exception.Error where
  exhibitExceptions = Aff.attempt

instance ExhibitExceptions Effect Exception.Error where
  exhibitExceptions = Exception.try


-- |Gathers exceptions and errors from `ExceptT e2 m a` computation
-- |into one `m Either e a` - pay attention: exceptions and ExceptT's
-- |Left-like errors are mapped to a same `e` - exceptions by
-- |`mapException` which can be `YourErrorTerm <<< show` if the term is
-- |`YourErrorTerm String` and Left-like errors by `mapError`
gatherErrors
  :: forall @x @e1 @e @m @a
   . ExhibitExceptions m x
  => Monad m
  => (x -> e)
  -> (e1 -> e)
  -> ExceptT e1 m a
  -> m (Either e a)
gatherErrors mapException mapError action =
  join
  <$> bimap mapException (lmap $ mapError)
  <$> (exhibitExceptions $ runExceptT action)


-- |Like `gatherErrors` but returns a computation
-- |under `ExceptT` collecting exceptions as `e` too
-- |(thanks to `mapException` mapper)
mergeErrors
  :: forall @x @e1 @e @m @a
   . ExhibitExceptions m x
  => Monad m
  => (x -> e)
  -> (e1 -> e)
  -> ExceptT e1 m a
  -> ExceptT e m a
mergeErrors mapException mapError action =
  ExceptT $ gatherErrors mapException mapError action


-- |Tries to return the `AppResourcePath` (safe/sandboxed abs path to file)
-- |from `AnyFile`, eg, passed to CLI options if (if it was really passed).
-- |If it was not, the default file name is used in the CWD.
-- |In the case of passed abs file as `mbAnyFile`, it just converts it to
-- |`AppResourcePath` (sandboxed path).
-- |XXX Ie, now we return it in CWD if it is relative, but in the future
-- |it can be data dir of the application
recognizePath
  :: RelFile -> Maybe AnyFile -> ExceptT String Effect AppResourcePath
recognizePath defaultFileName mbAnyFile = do
  cwd <- liftEffect $ getCwd
  let
    (sandboxDir /\ plainFilePath) =
      case mbAnyFile of
        Just (Left f)  -> rootDir /\ f
        Just (Right f) -> cwd /\ (cwd </> f)
        Nothing        -> cwd /\ (cwd </> defaultFileName)

    resCfgPath = sandbox sandboxDir plainFilePath

  case resCfgPath of
    Nothing -> throwError
               $ "Cannot sandbox the path "
              <> showPath plainFilePath
              <> " in sandbox dir "
              <> showPath sandboxDir
    Just r -> pure r
