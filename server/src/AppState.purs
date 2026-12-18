module AppState where

import Prelude

import Control.Monad.Except (ExceptT, throwError, lift)
import Effect (Effect)
import Data.Either (Either(..))
import AntiDdos as AntiDdos
import Cfg as Cfg


data Error
  = AntiDdosError String

newtype AppEnv = AppEnv
  {
    cfg      :: Cfg.Cfg
  , antiDdos :: AntiDdos.AntiDdosBackend
  }


newAppEnv :: Cfg.Cfg -> ExceptT Error Effect AppEnv
newAppEnv (Cfg.Cfg cfg) = do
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
