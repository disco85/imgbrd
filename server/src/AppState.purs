module AppState
  ( Error(..)
  , AppEnv(..)
  , newAppEnv'
  , newAppEnv
  ) where

import Prelude

import Control.Monad.Except
  (ExceptT, throwError, lift, withExceptT, mapExceptT)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Data.Either (Either(..))
import AntiDdos as AntiDdos
import Cfg as Cfg


data Error
  = AntiDdosError String
  | CfgError Cfg.Error

newtype AppEnv = AppEnv
  {
    cfg      :: Cfg.Cfg
  , antiDdos :: AntiDdos.AntiDdosBackend
  }


newAppEnv' :: Cfg.Cfg -> ExceptT Error Effect AppEnv
newAppEnv' (Cfg.Cfg cfg) = do
  eitherRefAllClients <- lift
    $ AntiDdos.newRefAntiDdos
    cfg.antiDdos
  case eitherRefAllClients of
    Left e -> throwError
            $ AntiDdosError
            $ "newAntiDdos failed: "
           <> show e
    Right refAllClients -> do
      pure $ AppEnv { cfg: Cfg.Cfg cfg
                    , antiDdos: refAllClients
                    }


newAppEnv :: Cfg.CfgPath -> ExceptT Error Aff AppEnv
newAppEnv cfgFilePath = do
  -- XXX `withExceptT` transforms the `Error` inside `Except Error m a`:
  cfg <- withExceptT CfgError $ Cfg.readCfg cfgFilePath
  -- XXX `mapExceptT` transforms `Error` and `m` and
  -- XXX the result `a` inside `Except Error m a`:
  mapExceptT liftEffect $ newAppEnv' cfg
