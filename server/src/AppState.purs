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
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Pathy (AbsDir, parseAbsDir)
import Pathy.Parser as PathyParser
import Data.Either (Either(..))
import Data.Bifunctor (bimap)
import Data.Maybe (maybe)
import Node.Process as Process
import AntiDdos as AntiDdos
import Cfg as Cfg


data Error
  = AntiDdosError String
  | CfgError Cfg.Error
  | InitialCwdError String


-- |Application "environment", ie, the environment for read monad
-- |(common data for whole the application)
newtype Env = Env
  {
    cfg        :: Cfg.Cfg
  , antiDdos   :: AntiDdos.AntiDdosBackend
  , initialCwd :: AbsDir
  }


-- |General constructor for application environment
class EnvConstructor a1 m where
  newEnv :: a1 -> ExceptT Error m Env

instance EnvConstructor Cfg.Cfg Effect where
  newEnv (Cfg.Cfg cfg) = do
    eitherRefAllClients <-
      lift $ AntiDdos.newRefAntiDdos cfg.antiDdos

    refAllClients <-
      withExceptT
        (AntiDdosError <<< ("newAntiDdos failed: " <> _) <<< show)
      $ liftEither eitherRefAllClients

    cwd <- lift Process.cwd
    initialCwd <- except
      $ maybe
          (Left
             $ InitialCwdError
             $ "Invalid initial absolute directory: "
            <> cwd)
          Right
      $ parseAbsDir PathyParser.posixParser cwd
    pure $ Env { cfg: Cfg.Cfg cfg
               , antiDdos: refAllClients
               , initialCwd: initialCwd
               }


instance EnvConstructor Cfg.CfgPath Aff where
  newEnv cfgFilePath = do
    -- XXX `withExceptT` transforms the `Error` inside `Except Error m a`:
    cfg <- withExceptT CfgError $ Cfg.readCfg cfgFilePath
    -- XXX `mapExceptT` transforms `Error` and `m` and
    -- XXX the result `a` inside `Except Error m a`:
    mapExceptT liftEffect $ newEnv cfg
