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


-- class Monad m <= MonadDb where
--   open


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
  :: forall a.
     SQLite.DB
  -> ExceptT SQLite.SQLiteError Effect a
  -> ExceptT Error Effect a
withTransaction db action = ExceptT do
  beginResult <-
    Common.gatherErrors @Exception.Error @_ @_ @_ @Unit
      (BeginError <<< show)
      (BeginError <<< show)
      $ SQLite.exec db "BEGIN TRANSACTION;"
  case beginResult of
    Left beginError -> pure $ Left beginError
    Right _ -> do

      (queryResult :: Either Error a) <-
        Common.gatherErrors @Exception.Error
          (QueryError <<< show)
          (QueryError <<< show)
          action

      case queryResult of
        Left queryError -> do

          rollbackResult <-
            Common.gatherErrors @Exception.Error
              (\e -> RollbackError
                {originalError: queryError
                ,rollbackError: show e})
              (\e -> RollbackError
                {originalError: queryError
                ,rollbackError: show e})
              $ SQLite.exec db "ROLLBACK;"

          pure $ Left case rollbackResult of
            Left rollbackError -> rollbackError
            Right _ -> queryError

        Right r -> do

          commitResult <-
            Common.gatherErrors @Exception.Error
              (CommitError <<< show)
              (CommitError <<< show)
              $ SQLite.exec db "COMMIT;"

          case commitResult of

            Left commitError -> do
              rollbackResult <-
                Common.gatherErrors @Exception.Error
                  (\e -> RollbackError
                    {originalError: commitError
                    ,rollbackError: show e})
                  (\e -> RollbackError
                    {originalError: commitError
                    ,rollbackError: show e})
                  $ SQLite.exec db "ROLLBACK;"

              pure $ Left case rollbackResult of
                Left rollbackError -> rollbackError
                Right _ -> commitError

            Right _ -> pure $ Right r

    -- outcome <- try (runExceptT action)
    -- case outcome of
    --   Left exception -> do
    --     -- Best-effort rollback.
    --     _ <- try (runExceptT (SQLite.exec db "ROLLBACK;"))
    --     -- Preserve the original runtime exception.
    --     throwError exception
    --   Right (Left err) -> do
    --     _ <- try (runExceptT (SQLite.exec db "ROLLBACK;"))
    --     pure (Left err)
    --   Right (Right value) -> do
    --     commit <- try (runExceptT (SQLite.exec db "COMMIT;"))
    --     case commit of
    --       Left exception -> do
    --         _ <- try (runExceptT (SQLite.exec db "ROLLBACK;"))
    --         throwError exception
    --       Right (Left err) -> do
    --         _ <- try (runExceptT (SQLite.exec db "ROLLBACK;"))
    --         pure (Left err)
    --       Right (Right _) ->
    --         pure (Right value)
