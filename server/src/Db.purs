module Db where

import Prelude

import Node.SQLite as SQLite
import Node.SQLite.Decoding (class Decode)
import Node.SQLite.Encoding (class Encode)
import Control.Monad.Except
  (ExceptT(..), throwError, lift, runExceptT, withExceptT, mapExceptT, except)
import Control.Monad.Error.Class
  (liftEither, try, class MonadThrow, class MonadError)
import Control.Monad.State.Trans
  (StateT(..), class MonadState, get, put)
import Prim.RowList (class RowToList)
import Effect.Exception as Exception
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect, class MonadEffect)
import Data.Maybe (Maybe(..), maybe, fromMaybe)
import Data.Newtype (class Newtype, unwrap)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\), type (/\))
import Data.Either (Either(..))
import Data.Bifunctor (lmap, rmap, bimap)
import Data.NonEmpty (NonEmpty)
import Data.NonEmpty as NonEmpty
import Data.Foldable (foldMap, foldl)
import Data.List (List)
import Data.List as List
import Pathy (AbsFile)
import Common as Common


-- |Will be executed on every connect to DB
defaultInitStmt :: String
defaultInitStmt =
  """PRAGMA journal_mode = WAL;
  PRAGMA synchronous = NORMAL;
  PRAGMA foreign_keys = ON;
  PRAGMA busy_timeout = 5000;
  """

data SqlFlag
  = BeginSql
  | CommitSql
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
  show BeginSql = "B"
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

mkSql :: SqlFlag -> String -> Sql
mkSql f s = Sql { flag: f, stmt: s }


data Error
  = QueryError String
  | BeginError String
  | CommitError String
  | RollbackError String
  | DisconnectedError
  | ReconnectionsEndError
  | ConnectError String
  | InitError String
  | DisconnectError String
  | ReconnectError String

instance Show Error where
  show (QueryError s) = "QueryError: " <> s
  show (BeginError s) = "BeginError: " <> s
  show (CommitError s) = "CommitError: " <> s
  show (RollbackError s) = "RollbackError: " <> s
  show DisconnectedError = "DisconnectedError"
  show ReconnectionsEndError = "ReconnectionsEndError"
  show (ConnectError s) = "ConnectError: " <> s
  show (InitError s) = "InitError: " <> s
  show (DisconnectError s) = "DisconnectError: " <> s
  show (ReconnectError s) = "ReconnectError: " <> s


-- |Makes the head of `prefix` as the result error, other error messages
-- |are the pre-history of it:
-- |
-- |```
-- |l=fromFoldable [CommitError "commit", QueryError "query"]
-- |ne=NonEmpty (ConnectError "connect") l
-- |prefixError ne (BeginError "begin")
-- |ConnectError: connect: CommitError: commit: QueryError: query: BeginError: begin
-- |```
stackErrorMessages :: Error -> Array Error -> Error -> Error
stackErrorMessages resultError errorsHistory e =
  let
    strPrefix =
      foldl
        (\s e_i -> s <> ": " <> show e_i)
        ""
        (errorsHistory <> [e])
  in
    mapErrorMessage (_ <> strPrefix) resultError


mapErrorMessage :: (String -> String) -> Error -> Error
mapErrorMessage fn e =
  case e of
    QueryError s -> QueryError $ fn s
    BeginError s -> BeginError $ fn s
    CommitError s -> CommitError $ fn s
    RollbackError s -> RollbackError $ fn s
    ConnectError s -> ConnectError $ fn s
    InitError s -> InitError $ fn s
    DisconnectError s -> DisconnectError $ fn s
    ReconnectError s -> ReconnectError $ fn s
    _ -> e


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
    execQuery
        :: forall inputRow outputRow rl
         . RowToList outputRow rl
        => Decode (Array (Record outputRow))
        => Encode (Record inputRow)
        => Sql
        -> Record inputRow
        -> ExceptT e m (Array (Record outputRow))


class Monad m <= MonadConnection e m where
  ensureConnected :: Sql -> ExceptT e m Unit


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
      $ beginTransaction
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
          Left <$> callRollbackTransaction @e @m queryError
        Right r -> do
          (commitResult :: Either Error Unit) <-
            Common.gatherErrors @Exception.Error @e
              (CommitError <<< show)
              (CommitError <<< show)
              commitTransaction

          case commitResult of
            Left commitError ->
              Left <$> callRollbackTransaction @e @m commitError
            Right _ -> pure $ Right r


-- |Helper-functions doing ROLLBACK of a transaction. It always returns
-- |the `originalError` but adds to its message a rollback error if it
-- |happens too.
callRollbackTransaction
  :: forall @e @m
   . MonadTransaction e m
  => Error
  -> m Error
callRollbackTransaction originalError = do
  rollbackResult <-
    Common.gatherErrors @Exception.Error @e
      (RollbackError <<< show)
      (RollbackError <<< show)
      rollbackTransaction
  pure $ case rollbackResult of
    Left rollbackError ->
      stackErrorMessages originalError [] rollbackError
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

mkHowToConnectSQLite :: AbsFile -> Maybe String -> HowToConnectSQLite
mkHowToConnectSQLite file mbInitStmt =
  HowToConnectSQLite
  { file: file
  , initStmt: fromMaybe defaultInitStmt mbInitStmt }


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




type SQLiteM = DbM (Reconnectable SQLite.DB HowToConnectSQLite)

withDisconnectableConnection
  :: forall a
   . Sql
  -> (SQLite.DB -> ExceptT SQLite.SQLiteError SQLiteM a)
  -> ExceptT Error SQLiteM a
withDisconnectableConnection (Sql sql) someQuery = do
  reconn <- lift get
  case reconn of
    Disconnected _ -> throwError DisconnectedError
    Connected reconnArgs -> do
      queryResult <-
        lift
          $ Common.gatherErrors
              @Exception.Error @SQLite.SQLiteError
              (QueryError <<< show)
              (QueryError <<< show)
              $ someQuery reconnArgs.connection

      case queryResult of
        Right rows -> pure rows
        Left queryError
          | sqlBetterToReconnect sql.flag ->
            if reconnArgs.tries >= maxReconnectionTries then
              throwError ReconnectionsEndError
            else do
              lift $ put $ BrokenConnection
                { howTo: reconnArgs.howTo
                , connection: reconnArgs.connection
                , reason: "Failed query: " <> show sql
                , tries: reconnArgs.tries
                }
              throwError DisconnectedError
          | otherwise -> throwError queryError
    BrokenConnection _ -> throwError DisconnectedError


















-- Conceptually (w/o `newtypes`):
--   st -> Effect (Tuple (Either e a) st)
instance MonadQuery Error SQLiteM
  where
    execQuery_ sql@(Sql sqlArgs) = --do
      withDisconnectableConnection sql
        \connection -> SQLite.exec
          connection
          sqlArgs.stmt

      -- reconn <- lift get
      -- case reconn of
      --   Disconnected _ -> throwError DisconnectedError
      --   Connected reconnArgs -> do
      --     execResult <-
      --       lift
      --         $ Common.gatherErrors
      --             @Exception.Error @SQLite.SQLiteError
      --             (QueryError <<< show)
      --             (QueryError <<< show)
      --             $ SQLite.exec
      --                 reconnArgs.connection
      --                 sqlArgs.stmt

      --     case execResult of
      --       Right _ -> pure unit
      --       Left execError
      --         | sqlBetterToReconnect sqlArgs.flag ->
      --           if reconnArgs.tries >= maxReconnectionTries then
      --             throwError ReconnectionsEndError
      --           else do
      --             lift $ put $ BrokenConnection
      --               { howTo: reconnArgs.howTo
      --               , connection: reconnArgs.connection
      --               , reason: "Failed execQuery_: " <> show sql
      --               , tries: reconnArgs.tries
      --               }
      --             throwError DisconnectedError
      --         | otherwise -> throwError execError
      --   BrokenConnection _ -> throwError DisconnectedError


    {- |Executes queries returning rows and optionally with parameters.

    XXX it has a signature! It's called EXPLICIT POLYMORPHISM -
    `execQuery` is polymorphic in `row` and `rl` - we use @row,
     as a visible type application with `SQLite.query @row`.

    How to call it:
    ```
    getObjectNames
      :: ExceptT Error
           (DbM (Reconnectable SQLite.DB HowToConnectSQLite))
           (Array (Record (id :: Int, filename :: String)))
    getObjectNames =
      execQuery
        (Sql
          { stmt: "SELECT id, filename FROM objects"
          , flag: QuerySql
          }
        )
      {}  -- w/o parameters
    ```

    Call with parameters would look like:
    ```
     objects <- execQuery sql
       { ownerId: 42
       , minSize: 1000
       }
    ```
    -}
    execQuery
      :: forall inputRow outputRow rl
       . RowToList outputRow rl
      => Decode (Array (Record outputRow))
      => Encode (Record inputRow)
      => Sql
      -> Record inputRow
      -> ExceptT Error SQLiteM (Array (Record outputRow))
    execQuery sql@(Sql sqlArgs) params = do
      withDisconnectableConnection sql
        \connection -> SQLite.query @outputRow
           connection
           sqlArgs.stmt
           params

      -- reconn <- lift get
      -- case reconn of
      --   Disconnected _ -> throwError DisconnectedError
      --   Connected reconnArgs -> do
      --     queryResult <-
      --       lift
      --         $ Common.gatherErrors
      --             @Exception.Error @SQLite.SQLiteError
      --             (QueryError <<< show)
      --             (QueryError <<< show)
      --             $ SQLite.query @outputRow
      --                 reconnArgs.connection
      --                 sqlArgs.stmt
      --                 params

      --     case queryResult of
      --       Right rows -> pure rows
      --       Left queryError
      --         | sqlBetterToReconnect sqlArgs.flag ->
      --           if reconnArgs.tries >= maxReconnectionTries then
      --             throwError ReconnectionsEndError
      --           else do
      --             lift $ put $ BrokenConnection
      --               { howTo: reconnArgs.howTo
      --               , connection: reconnArgs.connection
      --               , reason: "Failed execQuery: " <> show sql
      --               , tries: reconnArgs.tries
      --               }
      --             throwError DisconnectedError
      --         | otherwise -> throwError queryError
      --   BrokenConnection _ -> throwError DisconnectedError


defaultSQLiteOptions :: SQLite.Options
defaultSQLiteOptions = SQLite.defaultOptions


instance
  MonadConnection
    Error
    (DbM (Reconnectable SQLite.DB HowToConnectSQLite))
  where
    ensureConnected (Sql sqlArgs) = do
      reconn <- lift get
      case reconn of
        Connected _ -> pure unit
        Disconnected reconnArgs -> do
          mbConnectError <-
            lift $ safeConnectSQLiteAndRemember
              reconnArgs.howTo
          maybe (pure unit) throwError mbConnectError
        BrokenConnection reconnArgs
          | sqlBetterToReconnect sqlArgs.flag -> do
              if reconnArgs.tries >= maxReconnectionTries then
                throwError ReconnectionsEndError
              else do
                mbConnectError <-
                  lift $ safeReconnectSQLiteAndRemember
                    reconnArgs.howTo
                    (Just $ reconnArgs.connection /\ reconnArgs.tries)
                maybe (pure unit) throwError mbConnectError
          | otherwise -> throwError DisconnectedError


safeDisconnectSQLite :: SQLite.DB -> ExceptT Error Effect Unit
safeDisconnectSQLite db =
  ExceptT $ Common.gatherErrors
    @Exception.Error @SQLite.SQLiteError
    (DisconnectError <<< show)
    (DisconnectError <<< show)
    $ SQLite.close db


-- |Connects to SQLite file. Returns errors in `ExceptT`, but
-- |does not raises usual exceptions. Also it executes initial
-- |SQL statements.
safeConnectSQLite
  :: HowToConnectSQLite
  -> ExceptT Error Effect SQLite.DB
safeConnectSQLite (HowToConnectSQLite howTo) = do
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
    Right db -> pure db
    Left openError -> throwError openError

  -- Initialize database
  initResult <- lift $
    Common.gatherErrors
      @Exception.Error @SQLite.SQLiteError
      (InitError <<< show)
      (InitError <<< show)
      $ SQLite.exec db howTo.initStmt

  case initResult of
    Right _ -> pure db
    Left initError -> do
      let resultError = ConnectError "Cannot execute initial SQL statements"
      -- Initialization failed: close the handle!
      withExceptT
        -- ConnectError: ... InitError: ... DisconnectError
        (stackErrorMessages resultError [initError])
        (safeDisconnectSQLite db)  -- Not failed? Then the next:
      throwError
        -- ConnectError: ... InitError: ...
        (stackErrorMessages resultError [] initError)


-- |Reconnects and initializes SQLite db but also remembers it in
-- |DbM's state as `Connected`. If `mbOldConnectionInfo` is passed,
-- |connection from there will be closed and old tries will be
-- |incremented and saved as the new `tries` number, else they will be
-- |set to 0. So, if `mbOldConnectionInfo` is:
-- |
-- |  * Nothing: simple connecting.
-- |  * Just _ : reconnecting.
-- |
-- |If an error happens, it is returned under `Just`.
-- |`Nothing`: no errors. Real exceptions are prevented.
safeReconnectSQLiteAndRemember
  :: HowToConnectSQLite
  -> Maybe (SQLite.DB /\ Int)
  -> DbM (Reconnectable SQLite.DB HowToConnectSQLite) (Maybe Error)
safeReconnectSQLiteAndRemember howTo mbOldConnectionInfo = do
  let mbDb /\ mbOldTries =
        case mbOldConnectionInfo of
          Nothing -> Nothing /\ Nothing
          Just (a /\ b) -> Just a /\ Just b
  connectResult <- liftEffect $ runExceptT $ case mbDb of
    Nothing -> safeConnectSQLite howTo
    Just db -> safeReconnectSQLite howTo db
  case connectResult of
    Left e -> pure $ Just e
    Right db -> do
      DbM $ put $ Connected
        {
          howTo: howTo
        , connection: db
        , tries: maybe 0 (_ +1) mbOldTries
        }
      pure Nothing


safeConnectSQLiteAndRemember
  :: HowToConnectSQLite
  -> DbM (Reconnectable SQLite.DB HowToConnectSQLite) (Maybe Error)
safeConnectSQLiteAndRemember howTo
  = safeReconnectSQLiteAndRemember howTo Nothing


-- |First, disconnects then connects. Does not raise usual JS exceptions
safeReconnectSQLite
  :: HowToConnectSQLite
  -> SQLite.DB
  -> ExceptT Error Effect SQLite.DB
safeReconnectSQLite howTo db = do
  withExceptT
    (stackErrorMessages (ReconnectError "Cannot reconnect SQLite") [])
    (safeDisconnectSQLite db)
  safeConnectSQLite howTo


instance
  MonadTransaction
    Error
    (DbM (Reconnectable SQLite.DB HowToConnectSQLite))
  where
    beginTransaction =
      execQuery_ $ mkSql BeginSql "BEGIN;"
    rollbackTransaction =
      execQuery_  $ mkSql RollbackSql "ROLLBACK;"
    commitTransaction =
      execQuery_ $ mkSql CommitSql "COMMIT;"
