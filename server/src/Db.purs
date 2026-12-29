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
import Control.Monad.Reader.Trans (ReaderT(..), ask, runReaderT)
import Control.Monad.Reader.Class (class MonadAsk)
import Prim.RowList (class RowToList)
import Effect.Exception as Exception
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect, class MonadEffect)
import Data.Maybe (Maybe(..), maybe, fromMaybe, isJust, isNothing)
import Data.Newtype (class Newtype, unwrap)
import Data.String.Common as StringCommon
import Data.String.Pattern as StringPattern
import Data.String.NonEmpty as StringNonEmpty
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\), type (/\))
import Data.Either (Either(..), either)
import Data.Bifunctor (lmap, rmap, bimap)
import Data.NonEmpty (NonEmpty)
import Data.NonEmpty as NonEmpty
import Data.Foldable (foldMap, foldl, length)
import Data.FoldableWithIndex (foldMapWithIndex)
import Data.Semigroup.Foldable (foldl1)
import Data.List (List)
import Data.List as List
import Pathy (AbsFile)
import Effect.Ref as Ref
import Common as Common


-- TODO decide what to do with ensureConnected: the idea is to call
-- it sometimes/somewhere and for sqlBetterToReconnect - to do ROLLBACK
-- then reconnect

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


getErrorMessage :: Error -> Maybe StringNonEmpty.NonEmptyString
getErrorMessage e =
  case e of
    (QueryError s) -> from s
    (BeginError s) -> from s
    (CommitError s) -> from s
    (RollbackError s) -> from s
    DisconnectedError -> Nothing
    ReconnectionsEndError -> Nothing
    (ConnectError s) -> from s
    (InitError s) -> from s
    (DisconnectError s) -> from s
    (ReconnectError s) -> from s
  where
    from = StringNonEmpty.fromString <<< StringCommon.trim


-- |Helper-function showing either only the name of error (if no message)
-- |or the name and the message additionally (as "name: message")
showErrorMessage :: String -> String -> String
showErrorMessage errorName errorMessage =
  let
    errorMessage' = StringCommon.trim errorMessage
    errorName' = StringCommon.trim errorName
    res =
      if StringCommon.null errorMessage' then errorName'
      else if StringCommon.null errorName' then errorMessage'
      else errorName' <> ": " <> errorMessage'
  in res


instance Show Error where
  show (QueryError s) = showErrorMessage "QueryError" s
  show (BeginError s) = showErrorMessage "BeginError" s
  show (CommitError s) = showErrorMessage "CommitError" s
  show (RollbackError s) = showErrorMessage "RollbackError" s
  show DisconnectedError = "DisconnectedError"
  show ReconnectionsEndError = "ReconnectionsEndError"
  show (ConnectError s) = showErrorMessage "ConnectError" s
  show (InitError s) = showErrorMessage "InitError" s
  show (DisconnectError s) = showErrorMessage "DisconnectError" s
  show (ReconnectError s) = showErrorMessage "ReconnectError" s


-- |Makes the head of `prefix` as the result error, other error messages
-- |are the pre-history of it:
-- |
-- |```
-- |> stackErrorMessages (ConnectError "c") [QueryError "q1", QueryError "q2"] (BeginError "b")
-- |ConnectError: c: QueryError: q1: QueryError: q2: BeginError: b
-- |
-- |> stackErrorMessages (ConnectError "") [QueryError "q1",QueryError "q2"] (BeginError "b")
-- |ConnectError: QueryError: q1: QueryError: q2: BeginError: b
-- |
-- |XXX Prefixing with the same error and without a message does not duplicate it
-- |> stackErrorMessages (ConnectError "") [ConnectError "q1",QueryError "q2"] (BeginError "b")
-- |ConnectError: q1: QueryError: q2: BeginError: b
-- |```
stackErrorMessages :: Error -> Array Error -> Either String Error -> Error
stackErrorMessages resultError errorsHistory lastError =
  let
    resultErrorWithoutMessage = isNothing $ getErrorMessage resultError
    strPrefix =
      foldMapWithIndex
        (\i e ->
          case i of
            0 | resultErrorWithoutMessage -> e
            _                             -> ": " <> e
        )
        (map show errorsHistory <> [either identity show lastError])
    strPrefix' =
      if isNothing (getErrorMessage resultError)
      then
        let
          resultErrorName = show $ mapErrorMessage (const "") resultError
        in
          StringCommon.replace
            (StringPattern.Pattern $ resultErrorName <> ": ")
            (StringPattern.Replacement "")
            strPrefix
      else strPrefix
  in
    mapErrorMessage (_ <> strPrefix') resultError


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
  ensureConnected :: ExceptT e m Unit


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
      stackErrorMessages originalError [] (Right rollbackError)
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

-- |Explains how to connect SQLite DB
newtype HowToConnectSQLite = HowToConnectSQLite
  {
    -- |Path to SQLite DB file
    file     :: AbsFile
    -- |Initial SQL statements
  , initStmt :: String
  }
derive instance Newtype HowToConnectSQLite _

mkHowToConnectSQLite :: AbsFile -> Maybe String -> HowToConnectSQLite
mkHowToConnectSQLite file mbInitStmt =
  HowToConnectSQLite
  { file: file
  , initStmt: fromMaybe defaultInitStmt mbInitStmt }


-- |The concrete type for which DB-related monads should be implemented.
-- |SQLite will have its own `st`
newtype DbM st a = DbM (ReaderT (Ref.Ref st) Effect a)

-- |Reads the state of `DbM` monad
getState :: forall st. DbM st st
getState = DbM do
  ref <- ask
  lift $ Ref.read ref

-- |Modifies the state inside `DbM` monad
putState :: forall st. st -> DbM st Unit
putState state = DbM do
  ref <- ask
  lift $ Ref.write state ref

derive newtype instance Functor (DbM st)
derive newtype instance Apply (DbM st)
derive newtype instance Applicative (DbM st)
derive newtype instance Bind (DbM st)
derive newtype instance Monad (DbM st)
derive newtype instance MonadAsk (Ref.Ref st) (DbM st)

-- instance MonadAsk st (DbM st) where
--   ask =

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
-- exhibitExceptions's arg is `DbM (ReaderT st Effect a)`,
-- and `ReaderT` is function :: st -> Effect a , under
-- `ReaderT` constructor. The function can fail, so we write
-- our own function (under ReaderT + DbM), which will call
-- the original function: \state -> ... (action state),
-- where `state` (for ReaderT the term is environment, not "state")
-- is `conn`. And we catch errors of the called original function
-- with `try`, process them and put into the state `Left err|Rigth a`.
-- XXX it is for any `conn`, ie, `DbM anything`
instance
  Common.ExhibitExceptions
    (DbM st)
    Exception.Error
  where
    exhibitExceptions (DbM (ReaderT action)) =
      DbM $ ReaderT $ Exception.try <<< action


-- |Alias for a type for which we implemented all DB related monads,
-- |ie it is a concrete monad, for SQLite.
type SQLiteDbM = DbM (Reconnectable SQLite.DB HowToConnectSQLite)


-- |Calls some SQL query `someQuery` passing it `SQLite.DB` low-level
-- |connection, taking into account that it can be broken, disconnected -
-- |it fails in this case. If `someQuery` fails, this function then
-- |will mark the connection in the state as `BrokenConnection`
withMarkingBroken
  :: forall a
   . Sql
  -> (SQLite.DB -> ExceptT SQLite.SQLiteError SQLiteDbM a)
  -> ExceptT Error SQLiteDbM a
withMarkingBroken (Sql sql) someQuery = do -- TODO rename markingBroken ?
  reconn <- lift getState                  -- TODO ensure => reconnecting
  case reconn of
    Disconnected _ ->
      throwError DisconnectedError
    BrokenConnection _ ->
      throwError DisconnectedError
    Connected reconnArgs -> do
      queryResult <-
        lift
          $ Common.gatherErrors
              @Exception.Error @SQLite.SQLiteError
              (QueryError <<< show)
              (QueryError <<< show)
              $ someQuery reconnArgs.connection
      case queryResult of
        Right rows ->
          pure rows
        Left queryError
          | sqlBetterToReconnect sql.flag ->
            if reconnArgs.tries >= maxReconnectionTries then
              throwError ReconnectionsEndError
            else do
              lift $ putState $ BrokenConnection
                { howTo: reconnArgs.howTo
                , connection: reconnArgs.connection
                , reason: "Failed query: " <> show sql
                , tries: reconnArgs.tries
                }
              throwError DisconnectedError
          | otherwise -> throwError queryError


instance MonadQuery Error SQLiteDbM
  where
    execQuery_ sql@(Sql sqlArgs) =
      withMarkingBroken sql \connection ->
        SQLite.exec
          connection
          sqlArgs.stmt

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
      -> ExceptT Error SQLiteDbM (Array (Record outputRow))
    execQuery sql@(Sql sqlArgs) params =
      withMarkingBroken sql \connection ->
        SQLite.query @outputRow
          connection
          sqlArgs.stmt
          params


defaultSQLiteOptions :: SQLite.Options
defaultSQLiteOptions = SQLite.defaultOptions


instance MonadConnection Error SQLiteDbM
  where
    ensureConnected = do
      {- Explanation of
      void $ lift $ runExceptT $ rollbackTransaction @Error @SQLiteDbM:

      rollbackTransaction :: ExceptT Error SQLiteDbM Unit

                  ----m----  ---------a--------
      runExceptT: SQLiteDbM (Either Error Unit)  ~  m a

      lift :: m a -> t m a       i.e.

            ------t------ ----m---- ---------a---------
      lift: ExceptT Error SQLiteDbM (Either Error Unit)

      `Either Error Unit` is now the ordinary result type `a` of the outer
       `ExceptT`. It is NOT interpreted as an error by `lift` --
      from error-position to the result-position. And ignore it with `void`
      -}
      void $ lift $ runExceptT $ rollbackTransaction @Error @SQLiteDbM
      reconn <- lift getState
      case reconn of
        Connected _ -> pure unit
        Disconnected reconnArgs -> do
          mbConnectError <-
            lift $ safeConnectSQLiteAndRemember
              reconnArgs.howTo
          maybe (pure unit) throwError mbConnectError
        BrokenConnection reconnArgs -> do
          if reconnArgs.tries >= maxReconnectionTries then
            throwError ReconnectionsEndError
          else do
            mbConnectError <-
              lift $ safeReconnectSQLiteAndRemember
                reconnArgs.howTo
                (Just $ reconnArgs.connection /\ reconnArgs.tries)
            maybe (pure unit) throwError mbConnectError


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
        (stackErrorMessages resultError [initError] <<< Right)
        (safeDisconnectSQLite db)  -- Not failed? Then the next:
      throwError
        -- ConnectError: ... InitError: ...
        (stackErrorMessages resultError [] $ Right initError)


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
  -> SQLiteDbM (Maybe Error)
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
      putState $ Connected
        {
          howTo: howTo
        , connection: db
        , tries: maybe 0 (_ + 1) mbOldTries
        }
      pure Nothing


safeConnectSQLiteAndRemember :: HowToConnectSQLite -> SQLiteDbM (Maybe Error)
safeConnectSQLiteAndRemember howTo
  = safeReconnectSQLiteAndRemember howTo Nothing


-- |First, disconnects then connects. Does not raise usual JS exceptions
safeReconnectSQLite
  :: HowToConnectSQLite
  -> SQLite.DB
  -> ExceptT Error Effect SQLite.DB
safeReconnectSQLite howTo db = do
  withExceptT
    (stackErrorMessages
      (ReconnectError "Cannot reconnect SQLite")
      []
    <<< Right)
    (safeDisconnectSQLite db)
  safeConnectSQLite howTo


instance MonadTransaction Error SQLiteDbM
  where
    beginTransaction =
      execQuery_ $ mkSql BeginSql "BEGIN;"
    rollbackTransaction =
      execQuery_  $ mkSql RollbackSql "ROLLBACK;"
    commitTransaction =
      execQuery_ $ mkSql CommitSql "COMMIT;"

{-
Bro, fetched! This time I read the actual latest [`Db.purs` on GitHub](https://github.com/disco85/imgbrd/blob/main/server/src/Db.purs?utm_source=chatgpt.com), all 602 lines. We're looking at the same version now. 😎

And I think your **third option is the best of the three**, with one refinement: I would make connection preparation part of the transaction boundary, but I would not make `ensureConnected` responsible for silently recovering arbitrary transaction failures.

Let me explain why, based on the code that's actually there.

## **What the current code does**

Currently:

- `execQuery_` and `execQuery` both call `withDisconnectableConnection`.
- `withDisconnectableConnection` checks the state and either executes against the existing connection or fails. It does not reconnect.
- `ensureConnected` is implemented, but nothing calls it.
- `withTransaction` calls `beginTransaction`, then the action, then commit or rollback. It doesn't ensure a connection first.

That's confirmed in the current source.&#x20;

[image](https://www.google.com/s2/favicons?domain=https://raw.githubusercontent.com\&sz=32)

GitHub



## **Comparing your three options**

### **1. The caller invokes&#x20;**`ensureConnected`

```purescript
ensureConnected
withTransaction action
```

This is flexible, but the caller has to understand the connection lifecycle and remember to do it. Also, two calls might be accidentally separated by unrelated operations.

I'd keep this capability available internally, but I wouldn't make it the normal application-level API.

### **2. Every&#x20;**`execQuery`**&#x20;invokes&#x20;**`ensureConnected`

I would reject this one.

Consider:

```purescript
withTransaction do
  execQuery insertSql params
  execQuery updateSql params
```

If the first query succeeds and the connection breaks before the second, automatically reconnecting would execute the second query on a different connection. The transaction is no longer atomic.

Even your proposed `ROLLBACK + reconnect` doesn't solve that: the second query would then continue after the failed transaction, unless you also abort the whole action.

The query methods should not independently decide to abandon the connection on which their enclosing transaction is running.

### **3.&#x20;**`withTransaction`**&#x20;ensures the connection once**

My preferred option

This matches the semantic boundary of a transaction:

```purescript
withTransaction action
```

Its sequence would be:

1. Ensure a usable connection.
2. Begin the transaction.
3. Execute the action.
4. Commit or roll back.

No reconnection in the middle.

If the connection breaks during the action, the transaction fails. The state becomes `BrokenConnection`, and the next independent operation can recover it.

This also makes the public API nicer: callers don't need to remember an extra `ensureConnected` call for transactions.

## **One important issue with your proposed rollback recovery**

You said:

> I only have to add ROLLBACK to ensureConnected (with ignoring of errors).

I agree with the idea, but I'd refine the implementation.

Your `ensureConnected` currently handles `BrokenConnection` like this:

```purescript
BrokenConnection reconnArgs
  | sqlBetterToReconnect sqlArgs.flag -> do
      ...
      safeReconnectSQLiteAndRemember
        reconnArgs.howTo
        (Just $ reconnArgs.connection /\ reconnArgs.tries)
```

And `safeReconnectSQLite` currently closes the old handle before opening a new one.&#x20;

[image](https://www.google.com/s2/favicons?domain=https://raw.githubusercontent.com\&sz=32)

GitHub



I'd make the recovery sequence:

```plaintext
BrokenConnection
       |
       v
Try ROLLBACK on old connection
       |
       +---- success ----+
       |                 |
       +---- failure ----+
                         |
                         v
                Close old connection
                         |
                         v
                  Open new connection
                         |
                         v
                      Connected
```

The rollback failure should not prevent reconnection. But I'd preserve its diagnostic information in logs or the connection's recovery reason.

There is an unavoidable limitation: if the previous transaction's `COMMIT` succeeded but the connection failed before your application received the result, `ROLLBACK` cannot undo that commit. So this is best-effort cleanup, not a guarantee of transaction atomicity after connection loss.

## **A refinement to the API**

Since `ensureConnected` would now be called at an operation boundary, I would remove its `Sql` argument:

```purescript
class Monad m <= MonadConnection e m where
  ensureConnected :: ExceptT e m Unit
```

Why? At that point we aren't deciding whether a particular SQL statement should reconnect. We're simply preparing the connection for a new independent operation.

Then `ensureConnected` can have straightforward behavior:

| State              | Action                          |
| ------------------ | ------------------------------- |
| `Connected`        | Do nothing                      |
| `Disconnected`     | Connect                         |
| `BrokenConnection` | Best-effort rollback, reconnect |

This also means `sqlBetterToReconnect` no longer needs to control reconnection policy. You may still need a separate way to classify actual connection failures.

**In fact, I noticed one issue in the current implementation:** `withDisconnectableConnection` only marks the connection `BrokenConnection` when `sqlBetterToReconnect` returns `true`. For `QuerySql` and `ExecSql`, it returns the SQLite error without changing the state. So a genuine connection failure during an ordinary query might leave the state marked `Connected`. We should eventually distinguish connection failures from ordinary SQL errors rather than relying solely on `SqlFlag`.&#x20;

[image](https://www.google.com/s2/favicons?domain=https://raw.githubusercontent.com\&sz=32)

GitHub



## **My final proposed structure**

**Application-level transaction**

```purescript
withTransaction action
```

Ensures connection once, then manages the transaction.

**Connection preparation**

```purescript
ensureConnected
```

Connects or recovers a broken connection. Never retries the transaction action.

**SQL execution**

```purescript
execQuery_ sql
execQuery sql params
```

Uses the current connection. Never reconnects.

**Transaction recovery**

```purescript
rollbackTransaction
```

Attempts rollback on the transaction's original connection; doesn't silently switch connections.

For queries outside transactions, you can expose a separate high-level wrapper later:

```purescript
withConnection action
```

It would ensure the connection once and execute a group of operations. That gives you the flexibility of option 1 without forcing every caller to manage the connection manually.

**So my vote: option 3 for transactions, plus a general&#x20;**`withConnection`**&#x20;boundary for non-transactional work. No reconnecting inside individual query methods.**

I think this is the cleanest architecture you've considered so far.
-}
