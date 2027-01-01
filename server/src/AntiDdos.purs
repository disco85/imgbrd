{- |Very simple ANTI-DDoS protection on the server side. The idea is:

we can have multiple Web-clients (identified by `Common.ClientId`). And the server can
constraint frequency of some special tasks execution using a time window (long `windowSize`): it
just counts the number of calls of a particular task. Every task has its own limit of calls
number in a window (but a window size is the same for each task). If calls number exceeded - the
call is "rejected" (see `isAllowed` function - it recommends a call to be rejected returning
appropriate `Decision`). When the window outdates (the `windowSize` is passed), such window is
removed and the counting starts a new window.  Every new client leads to a new client
slot. Restrictions are:

- client slots number
- tasks number inside a client slot
- number of calls of a task (this option is per task)

Optionally this protection can be turned off as well (see `noRestrictions`).
Simplified scheme of work (clients and tasks actually can overlap each other):

  :   client1   :   client2   :
  :      :      :      :      :
  :||||  :||    :|     :|     :
  :      :      :      :      :
  :task1 :task2 :task1 :task2 :
  :      :      :      :      :

IMPORTANT:

This implementation assumes that all access to the shared Ref happens
synchronously within a single JavaScript event loop.  Do not introduce
asynchronous boundaries between reading and updating the state without
adding appropriate synchronization.
-}

module AntiDdos
  ( newAntiDdos
  -- , newRefAntiDdos
  , AntiDdosM
  , runAntiDdosM
  , class MonadAntiDdos
  , isAllowed
  , isAllowedImpl
  , AntiDdosBackend(..)
  , AllClientWindows
  , TaskId(..)
  , Decision(..)
  , Error(..)
  , Options(..)
  , OptionsRecord'(..)
  , OptionsRecord(..)
  , defaultOptionsWith
  , Window
  , WindowOptions
  , AllClientWindowsContainer
  , ClientWindows
  , ClientWindowsContainer
  , class MonadStorage
  , readAllClientWindows
  , readOptions
  , modifyAllClientWindows
  , atomically
  ) where

import Prelude
import Common as Common
import Conv as Conv
import Control.Monad.Reader.Trans (ReaderT, ask, runReaderT)
import Control.Monad.Reader.Class (class MonadAsk)
import Control.Monad.Except (runExceptT, throwError)
import Data.Time.Duration (Milliseconds(..))
import Data.Either (Either)
import Data.List as List
import Data.Newtype (class Newtype, over, wrap, unwrap)
import Data.Map as Map
import Data.Foldable as Foldable
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Foreign as Foreign
import Simple.JSON as JSON
import Effect (Effect)
import Effect.Class (liftEffect, class MonadEffect)
import Effect.Ref as Ref


-- |Long running tasks
data TaskId
  = LinkPreviewTaskId

derive instance Eq TaskId
derive instance Ord TaskId
instance Show TaskId where
  show LinkPreviewTaskId = "LinkPreviewTaskId"


-- |Parameters of the ANTI-DDoS module, the base one is a setup of task windows
type WindowOptions =
  {
    -- |Max number of task calls within the task window
    maxCount :: Int
  }


-- |All parameters for ANTI-DDoS module
type OptionsRecord' milliseconds taskOptions =
  {
    -- |Max number of Web-clients
    maxClients     :: Int
    -- |Max number of tasks for any client
  , maxTasks       :: Int
    -- |Disable ANTI-DDoS module (all task call are allowed)
  , noRestrictions :: Boolean
    -- |The size of a window
  , windowSize     :: milliseconds -- Milliseconds
    -- |Common for all tasks maximum number of calls per task within a window,
    -- |or set it individually per task in `taskOptions`
  , tasksMaxCount  :: Maybe Int
    -- |Individual options per a task
  , taskOptions    :: taskOptions -- Map.Map TaskId WindowOptions
  }
type OptionsRecord
  = OptionsRecord' Milliseconds (Map.Map TaskId WindowOptions)
type JsonOptionsRecord
  = OptionsRecord' Number (Common.JsonMap TaskId WindowOptions)

newtype Options = Options OptionsRecord

derive newtype instance Show Options
derive instance Newtype Options _

instance JSON.ReadForeign TaskId where
  readImpl f = do
    s <- Foreign.readString f
    case s of
      "LinkPreviewTaskId" -> pure LinkPreviewTaskId
      _ -> Foreign.fail
           $ Foreign.TypeMismatch "TaskId"
           $ "Unknown TaskId: " <> s

instance JSON.WriteForeign TaskId where
  writeImpl = case _ of
    LinkPreviewTaskId -> Foreign.unsafeToForeign "LinkPreviewTaskId"

instance JSON.WriteForeign Options where
  writeImpl (Options o) =
    JSON.writeImpl
      ( o { windowSize = unwrap o.windowSize -- Milliseconds->Number
          , taskOptions = Conv.conv o.taskOptions
          } :: JsonOptionsRecord
      )

instance JSON.ReadForeign Options where
  readImpl f = do
    (o :: JsonOptionsRecord) <- JSON.readImpl f
    let r = o { windowSize = Milliseconds o.windowSize
              , taskOptions = Conv.conv o.taskOptions
              }
    pure $ Options r

instance Common.Default Options where
  def = Options
    { maxClients: 256
    , maxTasks: 256
    , noRestrictions: false
    , windowSize: Milliseconds 60_000.0
    , tasksMaxCount: Just 65_535
    , taskOptions: Map.empty
    }

-- |Allows to get default options with some function modifying them
defaultOptionsWith :: (OptionsRecord -> OptionsRecord) -> Options
defaultOptionsWith modFn =
  over Options modFn $ Common.def


-- |Time window: we count calls inside it, its size is limited (see `windowSize`).
-- |After its outdate, it is removed. New clients/calls create a new window.
data Window = Window
  {
    -- |When a window started
    start :: Milliseconds
    -- |The number of calls of some task inside this time window
  , count :: Int
  }


-- |Task windows (or client's windows) are per task:
type ClientWindowsContainer = Map.Map TaskId Window

type ClientWindows =
  {
    windows :: ClientWindowsContainer
  }

-- |Every client (indentified by `ClientId`) has its own windows
type AllClientWindowsContainer = Map.Map Common.ClientId ClientWindows

type AllClientWindows =
  {
    -- |All windows in the sub-system: they are behind reference, to be butable
    windows :: Ref.Ref AllClientWindowsContainer
    -- |Options used to create the ANTI-DDOS protection
  , options :: Options
  }

-- |Abstracting away from a concrete `Ref.Ref` type so the ANTI-DDoS algorithm can be used
-- |with other storages of task windows of all clients and their options: for load-balanced
-- |architecture it can be some memory stored cache, Redis, etc. In this case I have create
-- |a new type instead `AntiDdosM` and to implement for it this - `MonadStorage` interface.
-- |Sure, this interface could be with finer granulation - not to read data about all clients
-- |and tasks but tbh I don't expect this data to be small - but its modification will need
-- |to be atomic (transaction like, so to avoid race with a modification the same gotten data
-- |by different nodes/processes)
class MonadStorage m where
  readAllClientWindows   :: m AllClientWindowsContainer
  readOptions            :: m Options
  modifyAllClientWindows :: (AllClientWindowsContainer -> AllClientWindowsContainer) -> m Unit
  -- |it must guarantee that the entire enclosed computation is isolated, not merely that
  -- |individual reads and writes are atomic (transaction or atomic server-side operation)
  atomically             :: forall a. m a -> m a

-- |My concrete type for `MonadStorage` monad
newtype AntiDdosM res = AntiDdosM (ReaderT AllClientWindows Effect res)

-- Instances of classes required to be written so to treat `AntiDdosM` as a Monad:
derive newtype instance Apply AntiDdosM
derive newtype instance Functor AntiDdosM
derive newtype instance Applicative AntiDdosM
derive newtype instance Bind AntiDdosM
derive newtype instance MonadAsk AllClientWindows AntiDdosM
derive newtype instance MonadEffect AntiDdosM
derive newtype instance Monad AntiDdosM

-- |Implementation of `MonadStorage` interface for `AntiDdosM` type
instance MonadStorage AntiDdosM where
  readAllClientWindows = do
    allClients <- ask
    liftEffect $ Ref.read allClients.windows

  readOptions = do
    allClients <- ask
    pure allClients.options

  modifyAllClientWindows modFn = do
    allClients <- ask
    liftEffect $ Ref.modify_ modFn allClients.windows

  -- |for `Ref` based implementation we assume NodeJS serves a handler
  -- |in a single-thread loop (Effect monad!) so handlers are not
  -- |interleaved/overlapped. But other `MonadStorage` implementations
  -- |have to provide real atomicity!
  atomically computation = computation


instance Common.MonadClock AntiDdosM where
  getCurrentTime = liftEffect Common.timeNow


getClientsNumber :: AllClientWindowsContainer -> Int
getClientsNumber = Map.size

getTasksNumber :: ClientWindowsContainer -> Int
getTasksNumber = Map.size

getClientWindows :: Common.ClientId -> AllClientWindowsContainer -> Maybe ClientWindows
getClientWindows = Map.lookup

getTaskWindow :: TaskId -> ClientWindowsContainer -> Maybe Window
getTaskWindow = Map.lookup

-- |Builds `WindowOptions` for the task if they were configured. Else tries to build
-- |them from default common values if they were passed
getEffectiveTaskOptions :: Options -> TaskId -> Maybe WindowOptions
getEffectiveTaskOptions (Options options) taskId =
  case Map.lookup taskId options.taskOptions of
    Nothing ->
      map
        (\maxCount -> { maxCount })
        options.tasksMaxCount
    r -> r


mkTaskWindow :: Milliseconds -> Window
mkTaskWindow now = Window { start: now, count: 1 }

-- |Unconditionally increment the calls number inside a window. The control of bounds
-- |happens in `isAllowed` function where it is called (through `incrementClientTask`)
incrementTaskCalls :: Window -> Window
incrementTaskCalls (Window w) = Window $ w { count = w.count + 1 }

-- |Similar to `incrementTaskCalls` but modifies the mutable container of all windows.
-- |Sure the counter is incremented for a particular client and a task
incrementClientTask
  :: forall m
   . MonadStorage m
  => Common.ClientId
  -> TaskId
  -> m Unit
incrementClientTask clientId taskId =
  modifyAllClientWindows
    (Map.update (Just <<< incrementTask) clientId)
  where
    incrementTask clientWindows
      = { windows:
            Map.update
              (Just <<< incrementTaskCalls)
              taskId
              clientWindows.windows
        }


-- |Creates initial map: a window for some task, so a map with one entry: {task => window-started-now}
mkClientWindows :: TaskId -> Milliseconds -> ClientWindows
mkClientWindows taskId now
  = { windows: Map.singleton taskId $ mkTaskWindow now }


-- |Inserts an initial (1 entry) map of a window for a particular task, similarly to
-- |`mkClientWindows` but really inserts it in the all windows common container
insertClientWindows
  :: forall m
   . MonadStorage m
  => Common.ClientId
  -> TaskId
  -> Milliseconds
  -> m Unit
insertClientWindows clientId taskId now =
  modifyAllClientWindows
    (Map.insert clientId $ mkClientWindows taskId now)


-- |Inserts a new task in the windows of the client tasks. If such task exists,
-- |then replaces it. But if no such client, then no effect
insertTaskWindow
  :: forall m
   . MonadStorage m
  => Common.ClientId
  -> TaskId
  -> Milliseconds
  -> m Unit
insertTaskWindow clientId taskId now =
  modifyAllClientWindows (Map.update (Just <<< insertTask) clientId)
  where
    insertTask clientWindows
      = { windows:
            Map.insert
              taskId
              (mkTaskWindow now)
              clientWindows.windows
        }


{- |How much time is left now until the end of the window:

          __ this   if it is <= 0,
     now /   time   then retuns Nothing
      :<-->
start :   : the end
  :       :/of window
  :||     :
  :       :
  :task1  :
-}
remainsToWindow
  :: Milliseconds
  -> Milliseconds
  -> Milliseconds
  -> Maybe Milliseconds
remainsToWindow windowSize windowStart now =
  let d = (unwrap windowStart) + (unwrap windowSize) - (unwrap now) in
  if d > 0.0 then Just $ wrap d else Nothing


-- |The same as `remainsToWindow` but for all windows inside `ClientWindowsContainer`
remainsToClientWindows
  :: ClientWindowsContainer
  -> Milliseconds
  -> Milliseconds
  -> List.List Milliseconds
remainsToClientWindows clientWindowsContainer windowSize now =
  List.mapMaybe (\(Window w) -> remainsToWindow windowSize w.start now)
  $ Map.values clientWindowsContainer


{- |Finds how much time is left now until the end of the window of the slowest task.
I.e. the task that will outdate the last:

                            now
                            ·
                            ·
                         :⋯⋯clientN⋯⋯⋯:
                         :  ·▬▬▬▬▬▬▬▬▬:  <- this will
                         :⋯⋯taskM⋯⋯⋯⋯⋯:     be found
                :        :  ·         :
  :⋯⋯⋯client1⋯⋯⋯:⋯⋯⋯client2⋯·⋯⋯:
  :      :      :      :    ·▬▬:         <- this will
  :||||  :||    :|     :|   ·  :            be dropped
  :      :      :      :    ·  :            (too short)
  :task1⋯:task2⋯:task1⋯:⋯task3⋯:
  :      :      :      :    ·  :
-}
remainsToLastTask
  :: ClientWindowsContainer
  -> Milliseconds
  -> Milliseconds
  -> Maybe Milliseconds
remainsToLastTask clientWindowsContainer windowSize now =
  let slowestWindow
        = Foldable.maximum
        $ remainsToClientWindows clientWindowsContainer windowSize now
  in slowestWindow


-- |Calculates Retry-After when the number of clients exceeded
calcRetryAfterWhenClientsExceeded
  :: AllClientWindowsContainer
  -> Milliseconds
  -> Milliseconds
  -> Common.RetryAfter
calcRetryAfterWhenClientsExceeded allClientWindowsContainer windowSize now =
  let (allClientWindows :: List.List (Map.Map TaskId Window))
        = map (_.windows)
        $ Map.values allClientWindowsContainer
      (remainsToLastTaskOfAllClients :: List.List Milliseconds)
        = List.catMaybes
        $ map (\cwc -> remainsToLastTask cwc windowSize now) allClientWindows
      (mbRetryAfter :: Maybe Milliseconds)
        = Foldable.minimum remainsToLastTaskOfAllClients
  in
    Common.millisecToSec $ fromMaybe windowSize mbRetryAfter
  -- TODO + random delay


{- |Finds how much time is left now until the end of the window of the slowest task.
I.e. the task that will outdate the last:

              now
               ·
               ·
  :⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯client1⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯⋯ ⋯ ⋯ ⋯  ⋯
  :       :    ·  :
  :       :    ·▬▬:      <- earliest task
  :       :    ·  :         (will end first)
  :⋯task1⋯:⋯task2⋯:
  :       :    ·  :
             : ·▬▬▬▬▬▬▬: <- too long
             :⋯⋯task3⋯⋯:    to wait
             :         :
-}
remainsToEarliestTask
  :: ClientWindowsContainer
  -> Milliseconds
  -> Milliseconds
  -> Maybe Milliseconds
remainsToEarliestTask clientWindowsContainer windowSize now =
  let earliestWindow
        = Foldable.minimum
        $ remainsToClientWindows clientWindowsContainer windowSize now
  in earliestWindow


-- |Calculates Retry-After when the number of tasks exceeded
calcRetryAfterWhenTasksExceeded
  :: ClientWindowsContainer
  -> Milliseconds
  -> Milliseconds
  -> Common.RetryAfter
calcRetryAfterWhenTasksExceeded clientWindowsContainer windowSize now =
  Common.millisecToSec
  $ fromMaybe windowSize
  $ remainsToEarliestTask clientWindowsContainer windowSize now


-- |Calculates Retry-After when the number of task calls exceeded
calcRetryAfterWhenTaskExceeded
  :: Window
  -> Milliseconds
  -> Milliseconds
  -> Common.RetryAfter
calcRetryAfterWhenTaskExceeded (Window w) windowSize now =
  Common.millisecToSec
  $ fromMaybe windowSize
  $ remainsToWindow windowSize w.start now


-- |Removes outdated windows of tasks (aka `ClientWindows`), returns the new client windows (of tasks)
removeOutdatedClientWindows
  :: ClientWindows
  -> Milliseconds
  -> Milliseconds
  -> Maybe ClientWindows
removeOutdatedClientWindows client windowSize now =
  let clientWindows' = Map.mapMaybe removeOutdated client.windows
  in
    if Map.isEmpty clientWindows' then Nothing
    else Just { windows: clientWindows' }
  where
    removeOutdated (Window w)
      |(unwrap now) - (unwrap w.start) >= (unwrap windowSize) = Nothing
      |otherwise = Just $ Window w

-- |Removes outdated widnows of tasks of all clients. It is effectful bcs it modifies
-- |the reference in `AllClientWindows` (w/o to return something)
removeOutdatedWindowsAndClients
  :: forall m
   . MonadStorage m
  => Milliseconds
  -> Milliseconds
  -> m Unit
removeOutdatedWindowsAndClients windowSize now =
  modifyAllClientWindows (Map.mapMaybe removeOutdated)
  where
    removeOutdated clientWindows
      = removeOutdatedClientWindows clientWindows windowSize now


-- |The result of try to call a task. `RetryAfter` arg is for the Web client
-- |(must be set in HTTP header!) to retry the task
data Decision
  -- |Task may be called
  = Allowed
  -- |Too many calls of the task
  | TaskExceeded TaskId Common.RetryAfter
  -- |Zero calls are allowed for this task (`maxCount`=0)
  | TaskDisabled TaskId
  -- |Too many tasks: see `maxTasks`
  | TasksExceeded Common.ClientId Common.RetryAfter
  -- |Too many clients: see `maxClients`
  | ClientsExceeded Common.RetryAfter

derive instance Eq Decision

instance Show Decision where
  show Allowed = "Allowed"
  show (TaskExceeded taskId retryAfter)
    = "TaskExceeded " <> show taskId <> " " <> show retryAfter
  show (TaskDisabled taskId)
    = "TaskDisabled " <> show taskId
  show (TasksExceeded clientId retryAfter)
    = "TasksExceeded " <> show clientId <> " " <> show retryAfter
  show (ClientsExceeded retryAfter)
    = "ClientsExceeded " <> show retryAfter



data Error
  = InvalidArgMaxClients String
  | InvalidArgMaxTasks String
  | InvalidArgWindowSize String
  | InvalidArgTasksMaxCount String
  | InvalidArgMaxCount String

derive instance Eq Error

instance Show Error where
  show (InvalidArgMaxClients s) = s
  show (InvalidArgMaxTasks s) = s
  show (InvalidArgWindowSize s) = s
  show (InvalidArgTasksMaxCount s) = s
  show (InvalidArgMaxCount s) = s

-- |ADT to support multiple backends (for 1 NodeJS, for load-balanced...)
data AntiDdosBackend
  = RefBackend AllClientWindows
  -- | SqliteBacked SqliteConnection
  -- | MemcachedBacked MemcachedConnection


-- |Creates main data for the ANTI-DDoS
newAntiDdos :: Options -> Effect (Either Error AllClientWindows)
newAntiDdos (Options options) = runExceptT do
  unless (options.maxClients > 0)
    $ throwError $ InvalidArgMaxClients "ANTI-DDoS maxClients must be > 0"
  unless (options.maxTasks > 0)
    $ throwError $ InvalidArgMaxTasks "ANTI-DDoS maxTasks must be > 0"
  unless (unwrap options.windowSize > 0.0)
    $ throwError $ InvalidArgWindowSize "ANTI-DDoS windowSize must be > 0.0"
  unless (maybe true (_ >= 0) options.tasksMaxCount)
    $ throwError $ InvalidArgTasksMaxCount "ANTI-DDoS tasksMaxCount must be >= 0"
  when (Foldable.any (\el -> el.maxCount < 0) options.taskOptions)
    $ throwError $ InvalidArgMaxCount "ANTI-DDoS tasks maxCount must be >= 0"
  -- let options' = options { taskOptions = Map.fromFoldable options.taskOptions }
  allClients <- liftEffect $ Ref.new Map.empty
  pure { windows: allClients, options: Options options }


-- newRefAntiDdos :: Options -> Effect (Either Error AntiDdosBackend)
-- newRefAntiDdos options = do
--   res <- newAntiDdos options
--   pure $ map RefBackend res


-- |Runs the concrete implementation of `MonadStorage` interface: for a type `AntiDdosM`
runAntiDdosM
  :: forall a
   . AllClientWindows
  -> AntiDdosM a
  -> Effect a
runAntiDdosM env (AntiDdosM computation) =
  runReaderT computation env


-- |Checks if a client may execute some task now. The time moment `now` is needed
-- |to decide where we are inside windows, also - to calculate Retry-After
isAllowedImpl
  :: forall m
   . MonadStorage m
  => Common.MonadClock m
  => Common.ClientId
  -> TaskId
  -> m Decision
isAllowedImpl clientId taskId = atomically do
  now <- Common.getCurrentTime
  options@(Options optionsRecord) <- readOptions
  if optionsRecord.noRestrictions then pure Allowed
  else do
    -- remove outdated windows and clients if they have not tasks more...
    removeOutdatedWindowsAndClients optionsRecord.windowSize now
    -- look for options for such task...
    case getEffectiveTaskOptions options taskId of
      Nothing ->
        -- no options for such task, so allowed, by default...
        pure Allowed
      Just taskOptions -> do
        if taskOptions.maxCount == 0 then
          -- regardless to task existence: if the allowed number of it calls is 0...
          pure $ TaskDisabled taskId
        else do
          -- maybe the task exists, maybe no, but it may have more than 0 calls...
          allClientWindowsContainer <- readAllClientWindows
          -- there are options for task, try to find such client...
          case getClientWindows clientId allClientWindowsContainer of
            Nothing ->
              -- no such client...
              if getClientsNumber allClientWindowsContainer >= optionsRecord.maxClients then do
                -- no such client and no room to add it...
                let retryAfter = calcRetryAfterWhenClientsExceeded
                                   allClientWindowsContainer
                                   optionsRecord.windowSize
                                   now
                pure $ ClientsExceeded retryAfter
              else do
                -- no such client but there is room to create one...
                insertClientWindows clientId taskId now
                pure Allowed
            Just client -> do
              let clientWindowsContainer = client.windows
              -- the client exists, find such task...
              case getTaskWindow taskId clientWindowsContainer of
                Nothing ->
                  -- no such task before called...
                  if getTasksNumber clientWindowsContainer >= optionsRecord.maxTasks then do
                    -- no such task and no room to add it...
                    let retryAfter
                          = calcRetryAfterWhenTasksExceeded
                              clientWindowsContainer
                              optionsRecord.windowSize
                              now
                    pure $ TasksExceeded clientId retryAfter
                  else do
                    -- no such task but there is room to create it...
                    insertTaskWindow clientId taskId now
                    pure Allowed
                Just taskWindow@(Window w) ->
                  -- such task exists...
                  if w.count >= taskOptions.maxCount then do
                    -- task calls exceeded...
                    let retryAfter
                          = calcRetryAfterWhenTaskExceeded
                              taskWindow
                              optionsRecord.windowSize
                              now
                    pure $ TaskExceeded taskId retryAfter
                  else do
                    -- can be called, increment counter...
                    incrementClientTask clientId taskId
                    pure Allowed


class Monad m <= MonadAntiDdos m where
  isAllowed :: Common.ClientId -> TaskId -> m Decision


-- isAllowedEff
--   :: AntiDdosBackend
--   -> Common.ClientId
--   -> TaskId
--   -> Effect Decision
-- isAllowedEff backend clientId taskId =
--   case backend of
--     RefBackend env -> runAntiDdosM env $ isAllowed clientId taskId

    -- SqliteBacked connection ->
    --   runReaderT
    --     (runSqliteAntiDdosM clientId taskId now)
    --     connection

    -- MemcachedBacked connection ->
    --   runReaderT
    --     (runMemcachedAntiDdosM clientId taskId now)
    --     connection
