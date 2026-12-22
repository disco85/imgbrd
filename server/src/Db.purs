module Db where

import Prelude

import Node.SQLite as SQLite
import Control.Monad.Except
  (ExceptT(..), throwError, lift, runExceptT, withExceptT, mapExceptT, except)
import Control.Monad.Error.Class
  (liftEither, try, class MonadThrow, class MonadError)
import Effect.Exception as Exception
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect, class MonadEffect)
import Data.Either (Either(..))
import Data.Bifunctor (lmap, rmap, bimap)
import Common as Common


data Error
  = QueryError String
  | CommitError String
  | RollbackError String
  | ExceptionError String


instance Show Error where
  show (QueryError s) = "ExecError: " <> s
  show (CommitError s) = "CommitError: " <> s
  show (RollbackError s) = "RollbackError: " <> s
  show (ExceptionError s) = "ExceptionError: " <> s

-- class ExposeException m n e where
--   exposeException :: forall a. m a -> n (Either e a)

-- instance ExposeException (ExceptT SQLite.SQLiteError Effect) Effect Error where
--   exposeException action = do
--     res <- join <$> try $ runExceptT action
--     case res of
--       Left e -> throwError $ QueryError $ show e
--       Right r -> pure r

-- class Monad m <= MonadDb where
--   open

-- |Gathers exceptions and errors from `ExceptT e2 m a` computation
-- |into one `m Either e a` - pay attention: exceptions and ExceptT's
-- |Left-like errors are mapped to a same `e` - exceptions by
-- |`mapException` which can be `YourErrorTerm <<< show` if the term is
-- |`YourErrorTerm String` and Left-like errors by `mapError`
-- gatherErrors
--   :: forall e1 e2 m a e
--    . MonadError e1 m
--   => Monad m
--   => (e1 -> e) -> (e2 -> e) -> ExceptT e2 m a -> m (Either e a)
-- gatherErrors mapException mapError action =
--   join
--   <$> bimap mapException (lmap $ mapError)
--   <$> (try $ runExceptT action)



withTransaction
  :: forall a.
     SQLite.DB
  -> ExceptT SQLite.SQLiteError Effect a
  -> ExceptT SQLite.SQLiteError Effect a
withTransaction db action = do
  SQLite.exec db "BEGIN TRANSACTION;"
  ExceptT do
    -- in Effect:
    (aaa :: Either Error a) <-
      Common.gatherErrors @Exception.Error
        (ExceptionError <<< show) -- :: Exception.Error -> Error)
        (QueryError <<< show)
        action

    outcome <- try (runExceptT action)
    -- let
    --   -- Effect (Either ..Error (Either SQLiteError a0))
    --   (aaa :: ?_)
    --       =
    --         -- bimap (ExceptionError <<< show) (QueryError <<< show)
    --         (try $ runExceptT action)
    case outcome of
      Left exception -> do
        -- Best-effort rollback.
        _ <- try (runExceptT (SQLite.exec db "ROLLBACK;"))
        -- Preserve the original runtime exception.
        throwError exception
      Right (Left err) -> do
        _ <- try (runExceptT (SQLite.exec db "ROLLBACK;"))
        pure (Left err)
      Right (Right value) -> do
        commit <- try (runExceptT (SQLite.exec db "COMMIT;"))
        case commit of
          Left exception -> do
            _ <- try (runExceptT (SQLite.exec db "ROLLBACK;"))
            throwError exception
          Right (Left err) -> do
            _ <- try (runExceptT (SQLite.exec db "ROLLBACK;"))
            pure (Left err)
          Right (Right _) ->
            pure (Right value)
