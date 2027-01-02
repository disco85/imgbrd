module Db where

import Prelude

import Node.SQLite as SQLite
import Node.SQLite.Decoding (class Decode)
import Node.SQLite.Encoding (class Encode)
import Control.Alt ((<|>))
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
import Node.FS.Aff as FSAff
import Node.FS.Sync as FSSync-- (exists)
import Data.Identity (Identity)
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
import Foreign as Foreign
import Foreign.Index as ForeignIndex
import Type.Proxy (Proxy(..))
import Simple.JSON as JSON
import Pathy (AbsFile, AnyFile, SandboxedPath, (</>), rootDir, dir)
import Pathy.Sandboxed (sandboxAny)
import Effect.Ref as Ref
import TermMessage as TermMessage
import Common as Common
import Const as Const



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
  | ReconnectingError String
  | InitError String
  | DisconnectError String
  | ReconnectError String
  -- |Database from schema creation error
  | CreateError String
  | OptionsError String


instance TermMessage.Unmake Error where
  unmake (QueryError s) =
    "QueryError" /\ QueryError /\ Just s
  unmake (BeginError s) =
    "BeginError" /\ BeginError /\ Just s
  unmake (CommitError s) =
    "CommitError" /\ CommitError /\ Just s
  unmake (RollbackError s) =
    "RollbackError" /\ RollbackError /\ Just s
  unmake DisconnectedError =
    "DisconnectedError" /\ const DisconnectedError /\ Nothing
  unmake ReconnectionsEndError =
    "ReconnectionsEndError" /\ const ReconnectionsEndError /\ Nothing
  unmake (ConnectError s) =
    "ConnectError" /\ ConnectError /\ Just s
  unmake (ReconnectingError s) =
    "ReconnectingError" /\ ReconnectingError /\ Just s
  unmake (InitError s) =
    "InitError" /\ InitError /\ Just s
  unmake (DisconnectError s) =
    "DisconnectError" /\ DisconnectError /\ Just s
  unmake (ReconnectError s) =
    "ReconnectError" /\ ReconnectError /\ Just s
  unmake (CreateError s) =
    "CreateError" /\ CreateError /\ Just s
  unmake (OptionsError s) =
    "OptionsError" /\ OptionsError /\ Just s


instance Show Error where
  show = TermMessage.showTerm TermMessage.defaultDelim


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
      TermMessage.stackMessage
        TermMessage.defaultDelim originalError (Right rollbackError)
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

howToConnect :: forall db howTo. Reconnectable db howTo -> howTo
howToConnect (Disconnected args) = args.howTo
howToConnect (Connected args) = args.howTo
howToConnect (BrokenConnection args) = args.howTo


-- |Explains how to connect SQLite DB
newtype HowToConnectSQLite = HowToConnectSQLite
  {
    -- |Path to SQLite DB file
    file     :: Common.AppResourcePath
    -- |Initial SQL statements
  , initStmt :: String
  }

derive instance Newtype HowToConnectSQLite _
derive newtype instance Show HowToConnectSQLite

mkHowToConnectSQLite
  :: Common.AppResourcePath -> Maybe String -> HowToConnectSQLite
mkHowToConnectSQLite file mbInitStmt =
  HowToConnectSQLite
  { file: file
  , initStmt: fromMaybe defaultInitStmt mbInitStmt }

instance Common.Default HowToConnectSQLite where
  def =
    let defaultFile =
          sandboxAny
            $ rootDir
            </> dir (Proxy :: Proxy "etc")
            </> Const.sqliteFilename
    in
      HowToConnectSQLite
        {
          file: defaultFile -- XXX fake path tbh
        , initStmt: defaultInitStmt
        }

instance Common.Default (DbBackend' HowToConnectSQLite) where
  def = SQLiteBackend Common.def


-- |The concrete type for which DB-related monads should be implemented.
-- |SQLite will have its own `st`:
-- |    ------------action------------
-- |DbM (ReaderT (Ref.Ref st) Effect a)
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


type SQLiteReconnectable = Reconnectable SQLite.DB HowToConnectSQLite

-- |Alias for a type for which we implemented all DB related monads,
-- |ie it is a concrete monad, for SQLite.
type SQLiteDbM = DbM SQLiteReconnectable


{- |Creates Reader-based `SQLiteDbM` "monad" (actually the argument)
for it. Its usage:

  dbRef <- newSQLiteDbM howTo
  runDbM dbRef do
    ensureConnected
    execQuery_ sql

Alternative is:

  newSQLiteDbM
    :: HowToConnectSQLite
    -> Effect (SQLiteDbM Unit -> Effect Unit)
  newSQLiteDbM howTo = do
    ref <- Ref.new $ Disconnected { howTo }
    pure \action -> runDbM ref action

And the usage of such alternative:

  runSQLite <- newSQLiteDbM howTo
  runSQLite do
    ensureConnected
    execQuery_ sql
-}
newSQLiteDbM
  :: HowToConnectSQLite
  -> Effect (Ref.Ref SQLiteReconnectable)
newSQLiteDbM howTo =
  Ref.new $ Disconnected { howTo }


-- |Runs common `DbM` monad: in the `DbM` constructor there is a
-- |reader monad: `Ref st -> Effect a`, so to "run" (evaluate!)
-- |it I just should evaluate the function of the reader-monad:
-- |it requires `Ref st` argument obviously.
runDbM
  :: forall st a
   . Ref.Ref st
  -> DbM st a
  -> Effect a
runDbM ref (DbM action) =
  runReaderT action ref


class MarkingBroken m q a | m q -> a where
  withMarkingBroken :: Sql -> q -> ExceptT Error m a


-- |Calls some SQL query `someQuery` passing it `SQLite.DB` low-level
-- |connection, taking into account that it can be broken, disconnected -
-- |it fails in this case. If `someQuery` fails, this function then
-- |will mark the connection in the state as `BrokenConnection`
instance
  MarkingBroken
    SQLiteDbM
    (SQLite.DB -> ExceptT SQLite.SQLiteError SQLiteDbM a)
    a
  where
    withMarkingBroken (Sql sql) someQuery = do
      reconn <- lift getState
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
        SQLite.exec connection sqlArgs.stmt
        :: ExceptT SQLite.SQLiteError SQLiteDbM Unit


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
          connection sqlArgs.stmt params
          :: ExceptT
               SQLite.SQLiteError
               SQLiteDbM
               (Array (Record outputRow))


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


withReconnecting
  :: forall @e @m @a
   . MonadConnection e m
  => Show e
  => ExceptT e m a
  -> ExceptT Error m a
withReconnecting action = do
  withExceptT (wrapInError ReconnectingError) ensureConnected
  withExceptT (wrapInError ReconnectingError) action
  where
    wrapInError errorConstr e =
       TermMessage.stackMessage
         TermMessage.defaultDelim
         (errorConstr "")
       $ Left $ show e

---------------- test of compilation --------------------------
test_ :: ExceptT Error SQLiteDbM Unit
test_ =
  withReconnecting @Error @SQLiteDbM $
    execQuery_ (mkSql QuerySql "")
type MyRecord = { name::String, age::Int}
test :: ExceptT Error SQLiteDbM (Array MyRecord)
test =
  withReconnecting @Error @SQLiteDbM $
    execQuery (mkSql QuerySql "") {}
testTransaction :: ExceptT Error SQLiteDbM Unit
testTransaction =
  withReconnecting @Error @SQLiteDbM $
    withTransaction @Error @SQLiteDbM do
      execQuery_ (mkSql QuerySql "")
      execQuery_ (mkSql QuerySql "")
--------------------------------------------------------------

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
        (Right >>>
          TermMessage.stackMessages
          TermMessage.defaultDelim
          resultError
          [initError])
        (safeDisconnectSQLite db)  -- Not failed? Then the next:
      throwError
        -- ConnectError: ... InitError: ...
        (TermMessage.stackMessage
          TermMessage.defaultDelim
          resultError
        $ Right initError)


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
    (Right >>>
      TermMessage.stackMessage
        TermMessage.defaultDelim
        (ReconnectError "Cannot reconnect SQLite"))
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


class MonadCreate e m where
  create :: ExceptT e m Unit


instance MonadCreate Error SQLiteDbM where
  create = do
    reconn <- lift getState
    let
      howTo@(HowToConnectSQLite args) = howToConnect reconn
      sDbFilePath = Common.showPath args.file

    dbExists <- liftEffect $ FSSync.exists sDbFilePath
    when dbExists $
      throwError $ CreateError $
        "SQLite DB file "
          <> sDbFilePath
          <> " already exists in this directory"

    -- Open DB and execute initStmt:
    connectResult <-
      lift $ liftEffect $ runExceptT $ safeConnectSQLite howTo

    db <- case connectResult of
      Right db -> pure db
      Left e ->
        throwError
        $ TermMessage.stackMessage
            TermMessage.defaultDelim
            (CreateError "Cannot create SQLite database")
            (Right e)

    -- Execute the schema:
    schemaResult <-
      lift
      $ Common.gatherErrors
          @Exception.Error @SQLite.SQLiteError
          (CreateError <<< show)
          (CreateError <<< show)
            $ SQLite.exec db schema

    case schemaResult of
      Right _ ->
        mapExceptT liftEffect $ safeDisconnectSQLite db
      Left createError -> do
        -- Close the connection even if schema creation failed:
        closeResult <-
          liftEffect $ runExceptT $ safeDisconnectSQLite db
        case closeResult of
          Right _ -> throwError createError
          Left closeError ->
            throwError
              $ TermMessage.stackMessage
                  TermMessage.defaultDelim
                  createError
                  (Right closeError)


data DbBackend' sqliteArgs {- pgArgs -}
  = SQLiteBackend sqliteArgs
  -- | PgBackend pgArgs


type SQLiteFileOptions = { file :: Common.SomeJson AnyFile }
type SQLiteStmtOptions = { initStmt :: String }
type SQLiteFullOptions = { file :: Common.SomeJson AnyFile, initStmt :: String }

data SQLiteOptions
  = SQLiteFileOptions SQLiteFileOptions
  | SQLiteStmtOptions SQLiteStmtOptions
  | SQLiteFullOptions SQLiteFullOptions


type RawDbOptions = DbBackend' SQLiteOptions
type DbOptions = DbBackend' HowToConnectSQLite
type DbBackend = DbBackend' (Ref.Ref SQLiteReconnectable)

instance Show a => Show (DbBackend' a) where
  show (SQLiteBackend a) =
    "SQLiteBackend { " <> show a <> " }"


instance JSON.WriteForeign DbOptions where
  writeImpl (SQLiteBackend (HowToConnectSQLite howTo)) =
    JSON.writeImpl
      { sqlite:
         { file: Common.showPath howTo.file
         , initStmt: howTo.initStmt
         }
      }

instance JSON.WriteForeign RawDbOptions where
  writeImpl (SQLiteBackend (SQLiteFileOptions args)) =
    JSON.writeImpl
      { sqlite:
         { file: either
                   Common.showPath
                   Common.showPath
                 $ unwrap args.file
         }
      }
  writeImpl (SQLiteBackend (SQLiteFullOptions args)) =
    JSON.writeImpl
      { sqlite:
         { file: either
                   Common.showPath
                   Common.showPath
                 $ unwrap args.file
         , initStmt: args.initStmt
         }
      }
  writeImpl (SQLiteBackend (SQLiteStmtOptions args)) =
    JSON.writeImpl
      { sqlite:
         {
           initStmt: args.initStmt
         }
      }

instance JSON.ReadForeign RawDbOptions where
  readImpl f = do
    obj <- JSON.readImpl f
    if ForeignIndex.hasProperty @String @Identity "sqlite" obj then do
      opts <-
        ForeignIndex.readProp "sqlite" obj
      let
        read1 =
           SQLiteBackend <<< SQLiteFullOptions <$>
             JSON.readImpl @SQLiteFullOptions opts
        read2 =
           SQLiteBackend <<< SQLiteFileOptions <$>
             JSON.readImpl @SQLiteFileOptions opts
        read3 =
           SQLiteBackend <<< SQLiteStmtOptions <$>
             JSON.readImpl @SQLiteStmtOptions opts
      read1 <|> read2 <|> read3
    -- else if ... then
    --   ...
    else
      Foreign.fail
      $ Foreign.ForeignError
          "Expected either 'sqlite'" -- or 'pg' property"


-- |Validates `SQLiteOptions` which comes from raw config file
-- |(before validation) and clarifies it until `HowToConnectSQLite`
validateSQLiteOptions
  :: SQLiteOptions -> ExceptT Error Effect HowToConnectSQLite
validateSQLiteOptions sqliteOptions = do
  let
    mbFile /\ mbInitStmt = case sqliteOptions of
      SQLiteFileOptions args -> Just args.file /\ Nothing
      SQLiteFullOptions args -> Just args.file /\ Just args.initStmt
      SQLiteStmtOptions args -> Nothing /\ Just args.initStmt
    initStmt = maybe
                 defaultInitStmt
                 (_ <> ";\n" <> defaultInitStmt)
                 mbInitStmt
    file = maybe (Right Const.sqliteFilename) unwrap mbFile
  sqlitePath <-
    withExceptT
      (OptionsError <<< show)
      $ Common.recognizePath Const.sqliteFilename (Just file)
  pure $ HowToConnectSQLite { file: sqlitePath, initStmt: initStmt }

validateDbOptions
  :: RawDbOptions -> ExceptT Error Effect DbOptions
validateDbOptions (SQLiteBackend sqliteOptions) =
  SQLiteBackend <$> validateSQLiteOptions sqliteOptions


{-
`bump_limit`: the bump limit normally counts replies, not total
posts (OP + replies). If it is 300, reply 301 and subsequent replies
are accepted, but do not move the thread to the top.
Imagine a thread has reached its bump limit, and then a moderator
deletes some replies. Should it become bumpable again?
- If yes, derive the count from currently existing replies.
- If no, keep a separate bump_count that doesn't decrease when replies
are deleted.
Once a thread reaches its bump limit, it stays permanently capped.
That's MORE PREDICTABLE.

`thread_limit`: if it is 150, when a new thread is created and the
board already has 150, the server must remove an old thread from
the active catalog, usually the oldest / least recently bumped one.
The exact eviction policy is a separate decision:
- Delete the old thread and its posts.
- Archive it, if you support archives.
- Move it out of the active catalog.
The traditional imageboard interpretation is often that old threads
are pruned (deleted or archived or hidden).
The exact eviction policy is a separate decision:
- Delete the old thread and its posts.
- Archive it, if you support archives.
- Move it out of the active catalog.
The traditional imageboard interpretation is often that old threads

archived: Typically, archived threads:
- Remain readable.
- Remain accessible through direct URLs.
- Cannot receive new replies.
- Don't appear in the normal active thread listing.
- May appear in a separate archive listing or search.
Also archived media can remains accessible (or to be removed totally).
-}

schema :: String
schema = """
CREATE TABLE boards (
    id INTEGER PRIMARY KEY,
    name TEXT NOT NULL UNIQUE,
    title TEXT NOT NULL,
    created_by INTEGER REFERENCES users(id) ON DELETE SET NULL,
    created_at INTEGER NOT NULL,
    nsfw INTEGER NOT NULL DEFAULT 0,
    hidden INTEGER NOT NULL DEFAULT 0,
    bump_limit INTEGER,
    thread_limit INTEGER,
    media_policy TEXT NOT NULL DEFAULT 'allowed',

    CHECK (bump_limit IS NULL OR bump_limit >= 0),
    CHECK (thread_limit IS NULL OR thread_limit > 0),
    CHECK (media_policy IN ('allowed', 'denied', 'required')),
    CHECK (nsfw IN (0, 1)),
    CHECK (hidden IN (0, 1))
);

CREATE TABLE threads (
    id INTEGER PRIMARY KEY,
    board_id INTEGER NOT NULL,
    subject TEXT NOT NULL,
    created_by INTEGER REFERENCES users(id)
      ON DELETE SET NULL,
    created_at INTEGER NOT NULL,
    bumped_at INTEGER NOT NULL,
    archived_at INTEGER,
    locked INTEGER NOT NULL DEFAULT 0,
    nsfw INTEGER NOT NULL DEFAULT 0,
    status TEXT NOT NULL DEFAULT 'active',
    bump_count INTEGER NOT NULL DEFAULT 0,

    FOREIGN KEY (board_id) REFERENCES boards(id)
      ON DELETE CASCADE,
    CHECK (status IN ('active', 'archived')),
    CHECK (nsfw IN (0, 1)),
    CHECK (bump_count >= 0),
    CHECK (locked IN (0, 1)),
    CHECK (
      (status = 'active' AND archived_at IS NULL)
    OR
      (status = 'archived' AND archived_at IS NOT NULL))
);

CREATE TABLE posts (
    id INTEGER PRIMARY KEY,
    thread_id INTEGER NOT NULL,
    reply_to_post_id INTEGER,
    created_by INTEGER REFERENCES users(id)
      ON DELETE SET NULL,
    created_at INTEGER NOT NULL,
    subject TEXT,
    content TEXT NOT NULL,
    is_op INTEGER NOT NULL DEFAULT 0,
    password_hash TEXT,
    replies_to_email TEXT,
    tripcode_author TEXT,
    tripcode_secret TEXT,

    FOREIGN KEY (thread_id) REFERENCES threads(id)
      ON DELETE CASCADE,
    FOREIGN KEY (reply_to_post_id) REFERENCES posts(id)
      ON DELETE SET NULL
);

CREATE TABLE users (
    id INTEGER PRIMARY KEY,
    username TEXT NOT NULL UNIQUE,
    password_hash TEXT NOT NULL,
    created_at INTEGER NOT NULL,
    global_role TEXT NOT NULL DEFAULT 'user',

    CHECK (global_role IN ('user', 'moderator', 'admin'))
);

CREATE TABLE board_memberships (
    board_id INTEGER NOT NULL REFERENCES boards(id)
      ON DELETE CASCADE,
    user_id INTEGER NOT NULL REFERENCES users(id)
      ON DELETE CASCADE,
    role TEXT NOT NULL,

    PRIMARY KEY (board_id, user_id),
    CHECK (role IN ('owner', 'moderator'))
);

CREATE TABLE attachments (
    id INTEGER PRIMARY KEY,
    post_id INTEGER NOT NULL,
    file_path TEXT NOT NULL,
    orig_file_name TEXT NOT NULL,
    mime_type TEXT NOT NULL,
    file_size INTEGER NOT NULL,
    nsfw INTEGER NOT NULL DEFAULT 0,
    width INTEGER,
    height INTEGER,

    FOREIGN KEY (post_id) REFERENCES posts(id)
      ON DELETE CASCADE,
    CHECK (nsfw IN (0, 1)),
    CHECK (file_size >= 0),
    CHECK (width IS NULL OR width > 0),
    CHECK (height IS NULL OR height > 0)
);

CREATE TABLE board_hidden_countries (
  board_id INTEGER NOT NULL REFERENCES boards(id)
    ON DELETE CASCADE,
  country_code TEXT NOT NULL,

  PRIMARY KEY (board_id, country_code),
  CHECK (
    length(country_code) = 2
    AND country_code = upper(country_code))
);

CREATE TABLE thread_hidden_countries (
  thread_id INTEGER NOT NULL REFERENCES threads(id)
    ON DELETE CASCADE,
  country_code TEXT NOT NULL,

  PRIMARY KEY (thread_id, country_code),
  CHECK (
    length(country_code) = 2
    AND country_code = upper(country_code))
);

CREATE INDEX idx_posts_thread
  ON posts(thread_id, id);

CREATE INDEX idx_threads_board_status_bump
  ON threads(board_id, status, bumped_at DESC);

CREATE INDEX idx_board_memberships_user
  ON board_memberships(user_id);

CREATE INDEX idx_attachments_post
  ON attachments(post_id);

CREATE UNIQUE INDEX idx_posts_one_op_per_thread
  ON posts(thread_id) WHERE is_op = 1;
"""
