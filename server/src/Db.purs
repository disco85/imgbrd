module Db where

import Prelude

import Node.SQLite as SQLite
import Control.Monad.Except
  (ExceptT(..), throwError, lift, runExceptT, withExceptT, mapExceptT, except)
import Control.Monad.Error.Class
  (liftEither, try, class MonadThrow, class MonadError)
import Control.Monad.State.Trans
  (StateT(..), class MonadState, get, put)
import Effect.Exception as Exception
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect, class MonadEffect)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype, unwrap)
import Data.Tuple (Tuple(..))
import Data.Either (Either(..))
import Data.Bifunctor (lmap, rmap, bimap)
import Pathy (AbsFile)
import Common as Common

-- initStmt:
-- PRAGMA foreign_keys = ON;
-- PRAGMA synchronous = NORMAL;  etc....

data SqlFlag
  = CommitSql
  | RollbackSql
  | ExecSql
  | QuerySql


sqlBetterToReconnect :: SqlFlag -> Boolean
sqlBetterToReconnect flag =
  case flag of
    QuerySql -> false
    ExecSql -> false
    _ -> true


instance Show SqlFlag where
  show CommitSql = "C"
  show RollbackSql = "R"
  show ExecSql = "E"
  show QuerySql = "Q"

newtype Sql = Sql
  { stmt :: String
  , flag :: SqlFlag
  }

derive instance Newtype Sql _

instance Show Sql where
  show (Sql sqlArgs) = "SQL [" <> show sqlArgs.flag <> "] \"" <> sqlArgs.stmt <> "\""


data Error
  = QueryError String
  --|Begin transaction error
  | BeginError String
  | CommitError String
  | RollbackError
      { originalError :: Error
      , rollbackError :: String }
  | DisconnectedError
  | ReconnectionsEndError
  | ConnectError String
  | InitError String
  -- | ExceptionError String


instance Show Error where
  show (QueryError s) = "ExecError: " <> s
  show (BeginError s) = "BeginError: " <> s
  show (CommitError s) = "CommitError: " <> s
  show (RollbackError r)
    = "RollbackError: " <> r.rollbackError <> " after: "
   <> show r.originalError
  show DisconnectedError = "DisconnectedError"
  show ReconnectionsEndError = "ReconnectionsEndError"
  show (ConnectError s) = "ConnectError: " <> s
  show (InitError s) = "InitError: " <> s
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
    execQuery_ :: Sql -> ExceptT e m Unit
    -- execQuery
    --   :: forall a
    --    . DecodeRow a
    --   => Sql
    --   -> ExceptT e m (Array a)

class Monad m <= MonadConnection e m where
  ensureConnected :: Sql -> ExceptT e m Unit

-- TODO DbM will implement all these Monad*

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
          callRollbackTransaction @e @m queryError
        Right r -> do
          commitResult <-
            Common.gatherErrors @Exception.Error @e
              (CommitError <<< show)
              (CommitError <<< show)
              $ commitTransaction -- SQLite.exec db "COMMIT;"

          case commitResult of
            Left commitError ->
              callRollbackTransaction @e @m commitError
            Right _ -> pure $ Right r


-- |Helper-functions doing ROLLBACK of a transaction. Can be used in
-- |where any `a` as a result is expected: it returns only Left-case
-- |with the `originalError` or `rollbackError`
callRollbackTransaction
  :: forall @e @m @a
   . MonadTransaction e m
  => Error -> m (Either Error a)
callRollbackTransaction originalError = do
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



maxReconnectionTries :: Int
maxReconnectionTries = 10


data Reconnectable db howTo
  = Disconnected
      {
        -- |How to connect
        howTo :: howTo
      }
  | Connected
      {
        howTo      :: howTo
      , connection :: db
        -- |Number of reconnection attempts already made.
      , tries      :: Int
      }
  | BrokenConnection
      {
        howTo      :: howTo
      , connection :: db
      , reason     :: String
        -- |Number of reconnection attempts already made.
      , tries      :: Int
      }

newtype HowToConnectSQLite = HowToConnectSQLite
  {
    file     :: AbsFile
  , initStmt :: String
  }
derive instance Newtype HowToConnectSQLite _


newtype DbM st a = DbM (StateT st Effect a)

derive newtype instance Functor (DbM st)
derive newtype instance Apply (DbM st)
derive newtype instance Applicative (DbM st)
derive newtype instance Bind (DbM st)
derive newtype instance Monad (DbM st)
derive newtype instance MonadState st (DbM st)
-- XXX we need this instance, bcs we can use `SQLite.exec` inside
-- `MonadQuery e m` (in its `execQuery_`) but the type of `exec` is
--   :: forall m. MonadEffect m
--   => SQLite.DB -> String -> ExceptT SQLite.SQLiteError m Unit
-- Our `MonadQuery .. (DbM (Reconnectable SQLite.DB))` instance
-- has this `m`, it is `(DbM (Reconnectable SQLite.DB))`. `SQLite.exec`
-- can be called in MonadQuery's `execQuery_`: return types are same:
--   ExceptT e m Unit
-- `m` is fixed/declared in the instance:
--   (DbM (Reconnectable SQLite.DB))
-- `e` is `SQLiteError` in `exec` and instance's types,
-- so fine. But `SQlite.exec` requires `m` to be `MonadEffect` !
-- So, we derive `MonadEffect` for `DbM st`. It is read as:
-- >   FOR EVERY TYPE st, DbM st HAS A MonadEffect INSTANCE.
-- Ie, `DbM Int`, `DbM Unit`, etc are `MonadEffect` instances, ie,
-- you can use methods of this monad/type-class.
-- Btw, `DbM` has `Effect` inside, but it is irrelevant:
derive newtype instance MonadEffect (DbM st)

-- I need this instance to use `Common.gatherErrors` inside
-- `execQuery_`. Well, I will `lift` it there: from DbM... to
-- (ExceptT Error (DbM (Reconnectable DB))) - the type of
-- do-block inside `execQuery_`. How to write it -
-- exhibitExceptions's arg is `DbM (StateT st Effect a)`,
-- and `StateT` is function :: st -> Effect a , under
-- `StateT` constructor. The function can fail, so we write
-- our own function (under StateT + DbM), which will call
-- the original function: \state -> ... (action state),
-- where `state` is `conn`. And we catch errors of the called
-- original function with `try`, process them and put into
-- the state `Left err|Rigth a`.
-- XXX it is for any `conn`, ie, `DbM anything`
instance
  Common.ExhibitExceptions
    (DbM st)
    Exception.Error
  where
    exhibitExceptions (DbM (StateT action)) =
      DbM $ StateT \state -> do
        result <- Exception.try (action state)
        pure case result of
          Left err ->
            Tuple (Left err) state

          Right (Tuple a newState) ->
            Tuple (Right a) newState

-- Conceptually (w/o `newtypes`):
--   st -> Effect (Tuple (Either e a) st)
instance
  MonadQuery
    Error
    (DbM (Reconnectable SQLite.DB HowToConnectSQLite))
  where
    execQuery_ sql@(Sql sqlArgs) = do
      reconn <- lift get
      case reconn of
        Disconnected _ -> throwError DisconnectedError
        Connected reconnArgs -> do
          execResult <-
            lift
              $ Common.gatherErrors
                  @Exception.Error @SQLite.SQLiteError
                  (QueryError <<< show)
                  (QueryError <<< show)
                  $ SQLite.exec reconnArgs.connection sqlArgs.stmt
          case execResult of
            Right _ -> pure unit
            Left execError
              | sqlBetterToReconnect sqlArgs.flag ->
                if reconnArgs.tries >= maxReconnectionTries then
                  throwError ReconnectionsEndError
                else do
                  lift $ put $ BrokenConnection
                    { howTo: reconnArgs.howTo
                    , connection: reconnArgs.connection
                    , reason: "Failed execQuery_: " <> show sql
                    , tries: reconnArgs.tries
                    }
                  throwError DisconnectedError
              | otherwise -> throwError execError
        BrokenConnection _ ->
          throwError DisconnectedError


defaultSQLiteOptions :: SQLite.Options
defaultSQLiteOptions = SQLite.defaultOptions


instance
  MonadConnection
    Error
    (DbM (Reconnectable SQLite.DB HowToConnectSQLite))
  where
    ensureConnected sql@(Sql sqlArgs) = do
      reconn <- lift get
      case reconn of
        Disconnected reconnArgs -> do
          connectResult <-
            liftEffect $ runExceptT $
              connectSQLite reconnArgs.howTo
          case connectResult of
            Left e -> throwError e
            Right db ->
              lift $ put $ Connected
                {
                  howTo: reconnArgs.howTo
                , connection: db
                , tries: 0
                }
        Connected _ -> pure unit
        BrokenConnection reconnArgs
          | sqlBetterToReconnect sqlArgs.flag -> do
              if reconnArgs.tries >= maxReconnectionTries then
                throwError ReconnectionsEndError
              else do
                connectResult <-
                  liftEffect $ runExceptT $
                    connectSQLite reconnArgs.howTo
                case connectResult of
                  Left e -> throwError e
                  Right db ->
                    lift $ put $ Connected
                      {
                        howTo: reconnArgs.howTo
                      , connection: db
                      , tries: reconnArgs.tries + 1
                      }
          | otherwise -> throwError DisconnectedError


-- FIXME also close old connection!
-- TODO execute initStmt !
connectSQLite
  :: HowToConnectSQLite
  -> ExceptT Error Effect SQLite.DB
connectSQLite (HowToConnectSQLite howTo) = do
  -- Open database
  openResult <- lift $
    Common.gatherErrors
      @Exception.Error @SQLite.SQLiteError
      (ConnectError <<< show)
      (ConnectError <<< show)
      $ SQLite.open
          (Common.showPath howTo.file)
          defaultSQLiteOptions

  db <- case openResult of
    Left openError ->
      throwError openError
    Right db ->
      pure db

  -- Initialize database
  initResult <- lift $
    Common.gatherErrors
      @Exception.Error @SQLite.SQLiteError
      (InitError <<< show)
      (InitError <<< show)
      $ SQLite.exec db howTo.initStmt

  case initResult of
    Right _ ->
      pure db

    Left initError -> do
      -- Initialization failed: close the handle!
      closeResult <- lift $
        Common.gatherErrors
          @Exception.Error @SQLite.SQLiteError
          (ConnectError <<< show)
          (ConnectError <<< show)
          $ SQLite.close db -- TODO separate func + CloseError?

      case closeResult of
        Right _ ->
          throwError initError

        Left closeError ->
          throwError $ ConnectError $
            show initError
              <> "; additionally, closing the database failed: "
              <> show closeError




connectSQLiteAndRemember
  :: HowToConnectSQLite
  -> Maybe Int
  -> DbM (Reconnectable SQLite.DB HowToConnectSQLite) (Maybe Error)
connectSQLiteAndRemember howTo mbIncrementTries = do
  connectResult <- liftEffect $ runExceptT $ connectSQLite howTo
  case connectResult of
    Left e -> pure $ Just e
    Right db -> do
      DbM $ put $ Connected
        {
          howTo: howTo
        , connection: db
        , tries: maybe 0 (_ +1) mbIncrementTries
        }
      pure Nothing


-- class Monad m <= MonadDbConnection db m where
--   getConnection :: ExceptT DbError m db
--   reconnect :: ExceptT DbError m Unit
--   discardConnection :: m Unit


-- invalidateConnection — mark unusable and attempt to close.
-- getConnection — return an existing connection or create one.
-- openConnection — create and initialize a new connection.
