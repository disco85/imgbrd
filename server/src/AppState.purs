module AppState where

import Prelude
import Effect (Effect)
import AntiDdos as AntiDdos
import Cfg as Cfg


newtype AppEnv = AppEnv
  {
    cfg      :: Cfg.Cfg
  , antiDdos :: AntiDdos.AntiDdosBackend
  }


newAppEnv :: Cfg.Cfg -> Effect AppEnv
newAppEnv cfg = do
  pure AppEnv { cfg: cfg
              , antiDdos: antiDdos
              }
