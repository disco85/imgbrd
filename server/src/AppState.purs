module AppState
  ( Error(..)
  , Env(..)
  , class EnvConstructor
  , newEnv
  ) where

import Prelude

import Control.Monad.Except
  (ExceptT, throwError, lift, withExceptT, mapExceptT, except)
import Control.Monad.Error.Class (liftEither)
import Control.Monad.Reader.Trans
  (class MonadAsk, ReaderT, ask)
import Effect.Class (class MonadEffect, liftEffect)
-- import Control.Monad.Reader.Class (class MonadAsk)
import Effect (Effect)
import Effect.Aff (Aff)
import Pathy (AbsDir)
-- import Data.Either (Either(..))
-- import Data.Bifunctor (bimap)
-- import Data.Maybe (maybe)
import Data.Newtype (class Newtype)
import Effect.Ref as Ref
-- import Node.Process as Process
import AntiDdos as AntiDdos
import Cfg as Cfg
import Db as Db
import Common as Common


data Error
  = AntiDdosError String
  | CfgError Cfg.Error

instance Show Error where
  show (AntiDdosError s) = "AntiDdosError: " <> s
  show (CfgError e) = "CfgError: " <> show e


-- |Application "environment", ie, the environment for read monad
-- |(common data for whole the application).
newtype Env = Env
  {
-- XXX Here are concrete types: if to decide to switch to another
-- XXX "backend" for AntiDdos or another Db, etc - `antiDdos`, `db` types
-- XXX should be changed here
    cfg        :: Cfg.Cfg
  , antiDdos   :: AntiDdos.AllClientWindows
  , db         :: Ref.Ref Db.SQLiteReconnectable
  , initialCwd :: AbsDir
  }

derive instance Newtype Env _

-- |General constructor for application environment
class EnvConstructor a1 m where
  newEnv :: a1 -> ExceptT Error m Env

instance EnvConstructor Cfg.Cfg Effect where
  newEnv (Cfg.Cfg cfg) = do
    eitherRefAllClients <-
      lift $ AntiDdos.newAntiDdos cfg.antiDdos

    refAllClients <-
      withExceptT
        (AntiDdosError <<< ("newAntiDdos failed: " <> _) <<< show)
      $ liftEither eitherRefAllClients

    dbRef <-
      case cfg.db of
        Db.SQLiteBackend args -> lift $ Db.newSQLiteDbM args

    initialCwd <- lift Common.getCwd

    pure $ Env { cfg: Cfg.Cfg cfg
               , antiDdos: refAllClients
               , db: dbRef
               , initialCwd: initialCwd
               }


instance EnvConstructor Common.AppResourcePath Aff where
  newEnv cfgFilePath = do
    -- XXX `withExceptT` transforms the `Error` inside `Except Error m a`:
    cfg <- withExceptT CfgError $ Cfg.readCfg cfgFilePath
    -- XXX `mapExceptT` transforms `Error` and `m` and
    -- XXX the result `a` inside `Except Error m a`:
    mapExceptT liftEffect $ newEnv cfg


newtype AppM a = AppM (ReaderT Env (ExceptT Error Aff) a)

derive newtype instance Functor AppM
derive newtype instance Apply AppM
derive newtype instance Applicative AppM
derive newtype instance Bind AppM
derive newtype instance Monad AppM
derive newtype instance MonadEffect AppM

instance MonadAsk Env AppM => AntiDdos.MonadAntiDdos AppM where
  isAllowed clientId taskId = do
    Env env <- ask
    liftEffect $
      AntiDdos.runAntiDdosM env.antiDdos $
        AntiDdos.isAllowedImpl clientId taskId
