module Db where

import Prelude

import Node.SQLite as SQLite
import Control.Monad.Except
  (ExceptT(..), throwError, lift, runExceptT, withExceptT, mapExceptT, except)
import Control.Monad.Error.Class
  (liftEither, try, class MonadThrow, class MonadError)
import Control.Monad.State.Trans (StateT(..))
import Effect.Exception as Exception
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect, class MonadEffect)
import Data.Either (Either(..))
import Data.Bifunctor (lmap, rmap, bimap)
import Common as Common


data Error
  = QueryError String
  --|Begin transaction error
  | BeginError String
  | CommitError String
  | RollbackError
      { originalError :: Error
      , rollbackError :: String }
  -- | ExceptionError String


instance Show Error where
  show (QueryError s) = "ExecError: " <> s
  show (BeginError s) = "BeginError: " <> s
  show (CommitError s) = "CommitError: " <> s
  show (RollbackError r)
    = "RollbackError: " <> r.rollbackError <> " after: "
   <> show r.originalError
  -- show (ExceptionError s) = "ExceptionError: " <> s


class
  ( Show e
  , Monad m
  , Common.ExhibitExceptions m Exception.Error
  )
  <= MonadTransaction e m where
    beginTransaction :: ExceptT e m Unit
    rollbackTransaction :: ExceptT e m Unit
    commitTransaction :: ExceptT e m Unit

class MonadQuery e m where
    execQuery_ :: String -> ExceptT e m Unit


-- |Executes some SQL query `action` of type `ExceptT Error ...`
-- |within a transaction. It does not allow nested transactions:
-- |the result is unidentified (the second BEGIN will fail if a
-- |transaction is already active). For nesting SAVEPOINT should
-- |be implemented, see: https://www.sqlite.org/lang_savepoint.html
-- |
-- |Another special case:
-- | 1. Query fails.
-- | 2. Rollback fails.
-- | 3. Your function returns RollbackError.
-- |The connection might still have an ACTIVE transaction.
-- |This means the caller should not blindly continue using the
-- |connection as if it were in a clean state. It might want to
-- |DISCARD or RESET THE CONNECTION after a ROLLBACK failure.
withTransaction
  :: forall @e @m @a
   . MonadTransaction e m
  => ExceptT e m a
  -> ExceptT Error m a
withTransaction action = ExceptT do
  -- Inside `m (Either Error a)`...
  beginResult <-
    Common.gatherErrors @Exception.Error @e
      (BeginError <<< show)
      (BeginError <<< show)
      $ beginTransaction -- SQLite.exec db "BEGIN TRANSACTION;"
  case beginResult of
    Left beginError -> pure $ Left beginError
    Right _ -> do

      (queryResult :: Either Error a) <-
        Common.gatherErrors @Exception.Error @e
          (QueryError <<< show)
          (QueryError <<< show)
          action

      case queryResult of
        Left queryError ->
          rollback @e @m queryError
        Right r -> do
          commitResult <-
            Common.gatherErrors @Exception.Error @e
              (CommitError <<< show)
              (CommitError <<< show)
              $ commitTransaction -- SQLite.exec db "COMMIT;"

          case commitResult of
            Left commitError ->
              rollback @e @m commitError
            Right _ -> pure $ Right r


-- |Helper-functions doing ROLLBACK of a transaction. Can be used in
-- |where any `a` as a result is expected: it returns only Left-case
-- |with the `originalError` or `rollbackError`
rollback
  :: forall @e @m @a
   . MonadTransaction e m
  => Error -> m (Either Error a)
rollback originalError = do
  rollbackResult <-
    Common.gatherErrors @Exception.Error @e
      (\e -> RollbackError
        {originalError: originalError
        ,rollbackError: show e})
      (\e -> RollbackError
        {originalError: originalError
        ,rollbackError: show e})
      $ rollbackTransaction -- SQLite.exec db "ROLLBACK;"

  pure $ Left case rollbackResult of
    Left rollbackError -> rollbackError
    Right _ -> originalError



data Connection db
  = Disconnected
  | Connected db
  | BrokenConnection db


newtype DbM db a = DbM (StateT (Connection db) Effect a)
type SQLiteDbM a = DbM SQLite.DB

-- TODO instance for MonadDb
-- instance MonadTransaction SQLite.SQLError Effect where
--   execQuery =



-- invalidateConnection — mark unusable and attempt to close.
-- getConnection — return an existing connection or create one.
-- openConnection — create and initialize a new connection.
