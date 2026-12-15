{- |Very simple ANTI-DDoS protection on the server side. The idea is:

we can have multiple Web-clients (identified by `Common.ClientId`). And the server can constraint
frequency of some special tasks execution using a time window (long `windowSize`): it just counts
the number of calls of a particular task. Every task has its own limit of calls number in a window
(but a window size is the same for each task). If calls number exceeded - the call is "rejected"
(see `isAllowed` function - it recommends a call to be rejected returning False). When the window
outdates (the `windowSize` is passed), such window is removed and the counting starts a new window.
Every new client leads to a new client slot. Restrictions are:

- client slots number
- tasks number inside a client slot
- numer of calls of a task (this option is per task)

Optionally this protection can be turned off as well (see `noRestrictions`).
Simplified scheme of work (clients and tasks actually can overlap each other):

  :   client1   :   client2   :
  :      :      :      :      :
  :||||  :||    :|     :|     :
  :      :      :      :      :
  :task1 :task2 :task1 :task2 :
  :      :      :      :      :

-}
module AntiDdos where


import Prelude
import Common as Common
import Data.List as List
import Data.Map as Map
import Data.Foldable as Foldable
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Ref as Ref



-- |Retry-After in seconds >= 0, see
-- |https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Retry-After
type RetryAfter = Common.Sec


-- |Long running tasks
data TaskId
  = LinkPreviewTaskId

derive instance Eq TaskId
derive instance Ord TaskId


-- |Time window: we count calls inside it, its size is limited (see `windowSize`).
-- |After its outdate, it is removed. New clients/calls create a new window.
data Window = Window
  {
    -- |When a window started
    start :: Common.Millisec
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
  }


getClientsNumber :: AllClientWindowsContainer -> Int
getClientsNumber = Map.size

getTasksNumber :: ClientWindowsContainer -> Int
getTasksNumber = Map.size

getClientWindows :: Common.ClientId -> AllClientWindowsContainer -> Maybe ClientWindows
getClientWindows = Map.lookup

getTaskWindow :: TaskId -> ClientWindowsContainer -> Maybe Window
getTaskWindow = Map.lookup

mkTaskWindow :: Common.Millisec -> Window
mkTaskWindow now = Window { start: now, count: 1 }

-- |Unconditionally increment the calls number inside a window. The control of bounds
-- |happens in `isAllowed` function where it is called (through `incrementClientTask`)
incrementTaskCalls :: Window -> Window
incrementTaskCalls (Window w) = Window $ w { count = w.count + 1 }

-- |Similar to `incrementTaskCalls` but modifies the mutable container of all windows.
-- |Sure the counter is incremented for a particular client and a task
incrementClientTask
  :: AllClientWindows
  -> Common.ClientId
  -> TaskId
  -> Effect Unit
incrementClientTask allClients clientId taskId =
  Ref.modify_ (Map.update (Just <<< incrementTask) clientId) allClients.windows
  where
    incrementTask clientWindows
      = { windows: Map.update (Just <<< incrementTaskCalls) taskId clientWindows.windows }


-- |Creates initial map: a window for some task, so a map with one entry: {task => window-started-now}
mkClientWindows :: TaskId -> Common.Millisec -> ClientWindows
mkClientWindows taskId now = { windows: Map.singleton taskId $ mkTaskWindow now }


-- |Inserts an initial (1 entry) map of a window for a particular task, similarly to
-- |`mkClientWindows` but really inserts it in the all windows common container
insertClientWindows
  :: AllClientWindows
  -> Common.ClientId
  -> TaskId
  -> Common.Millisec
  -> Effect Unit
insertClientWindows allClients clientId taskId now =
  Ref.modify_ (Map.insert clientId $ mkClientWindows taskId now) allClients.windows


-- |Inserts a new task in the windows of the client tasks. If such task exists,
-- |then replaces it. But if no such client, then no effect
insertTaskWindow
  :: AllClientWindows
  -> Common.ClientId
  -> TaskId
  -> Common.Millisec
  -> Effect Unit
insertTaskWindow allClients clientId taskId now =
  Ref.modify_ (Map.update (Just <<< insertTask) clientId) allClients.windows
  where
    insertTask clientWindows
      = { windows: Map.insert taskId (mkTaskWindow now) clientWindows.windows }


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
  :: Common.Millisec
  -> Common.Millisec
  -> Common.Millisec
  -> Maybe Common.Millisec
remainsToWindow windowSize windowStart now =
  let d = windowStart + windowSize - now in
  if d > 0.0 then Just d else Nothing


-- |The same as `remainsToWindow` but for all windows inside `ClientWindowsContainer`
remainsToClientWindows
  :: ClientWindowsContainer
  -> Common.Millisec
  -> Common.Millisec
  -> List.List Common.Millisec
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
  -> Common.Millisec
  -> Common.Millisec
  -> Maybe Common.Millisec
remainsToLastTask clientWindowsContainer windowSize now =
  let slowestWindow
        = Foldable.maximum
        $ remainsToClientWindows clientWindowsContainer windowSize now
  in slowestWindow


-- |Calculates Retry-After when the number of clients exceeded
calcRetryAfterWhenClientsExceeded
  :: AllClientWindowsContainer
  -> Common.Millisec
  -> Common.Millisec
  -> RetryAfter
calcRetryAfterWhenClientsExceeded allClientWindowsContainer windowSize now =
  let (allClientWindows :: List.List (Map.Map TaskId Window))
        = map (_.windows)
        $ Map.values allClientWindowsContainer
      (remainsToLastTaskOfAllClients :: List.List Common.Millisec)
        = List.catMaybes
        $ map (\cwc -> remainsToLastTask cwc windowSize now) allClientWindows
      (mbRetryAfter :: Maybe Common.Millisec)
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
  -> Common.Millisec
  -> Common.Millisec
  -> Maybe Common.Millisec
remainsToEarliestTask clientWindowsContainer windowSize now =
  let earliestWindow
        = Foldable.minimum
        $ remainsToClientWindows clientWindowsContainer windowSize now
  in earliestWindow


-- |Calculates Retry-After when the number of tasks exceeded
calcRetryAfterWhenTasksExceeded
  :: ClientWindowsContainer
  -> Common.Millisec
  -> Common.Millisec
  -> RetryAfter
calcRetryAfterWhenTasksExceeded clientWindowsContainer windowSize now =
  Common.millisecToSec
  $ fromMaybe windowSize
  $ remainsToEarliestTask clientWindowsContainer windowSize now


-- |Calculates Retry-After when the number of task calls exceeded
calcRetryAfterWhenTaskExceeded
  :: Window
  -> Common.Millisec
  -> Common.Millisec
  -> RetryAfter
calcRetryAfterWhenTaskExceeded (Window w) windowSize now =
  Common.millisecToSec
  $ fromMaybe windowSize
  $ remainsToWindow windowSize w.start now


-- |Removes outdated windows of tasks (aka `ClientWindows`), returns the new client windows (of tasks)
removeOutdatedClientWindows
  :: ClientWindows
  -> Common.Millisec
  -> Common.Millisec
  -> Maybe ClientWindows
removeOutdatedClientWindows client windowSize now =
  let clientWindows' = Map.mapMaybe removeOutdated client.windows
  in
    if Map.isEmpty clientWindows' then Nothing
    else Just { windows: clientWindows' }
  where
    removeOutdated (Window w)|now - w.start > windowSize = Nothing
                             |otherwise = Just $ Window w

-- |Removes outdated widnows of tasks of all clients. It is effectful bcs it modifies
-- |the reference in `AllClientWindows` (w/o to return something)
removeOutdatedWindowsAndClients
  :: AllClientWindows
  -> Common.Millisec
  -> Common.Millisec
  -> Effect Unit
removeOutdatedWindowsAndClients allClients windowSize now =
  Ref.modify_ (Map.mapMaybe removeOutdated) allClients.windows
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
  -- |Too many tasks: see `maxTasks`
  | TasksExceeded Common.ClientId Common.RetryAfter
  -- |Too many clients: see `maxClients`
  | ClientsExceeded Common.RetryAfter


-- |Parameters of the ANTI-DDoS module, the base one is a setup of task windows
type WindowOptions =
  {
    -- |Max number of task calls within the task window
    maxCount :: Int
  }


-- |All parameters for ANTI-DDoS module
type Options =
  {
    -- |Max number of Web-clients
    maxClients     :: Int
    -- |Max number of tasks for any client
  , maxTasks       :: Int
    -- |Disable ANTI-DDoS module (all task call are allowed)
  , noRestrictions :: Boolean
    -- |The size of a window
  , windowSize     :: Common.Millisec
    -- |Individual options per a task
  , taskOptions    :: Map.Map TaskId WindowOptions
  }


-- |Main API call: checks if a client may execute some task now. The time moment `now`
-- |is needed to decide where we are inside windows, also - to calculate Retry-After
isAllowed
  :: Options
  -> AllClientWindows
  -> Common.ClientId
  -> TaskId
  -> Common.Millisec
  -> Effect Decision
isAllowed options allClients clientId taskId now =
  if options.noRestrictions then pure Allowed
  else do
    -- remove outdated windows and clients if they have not tasks more...
    removeOutdatedWindowsAndClients allClients options.windowSize now
    -- look for options for such task...
    case Map.lookup taskId options.taskOptions of
      Nothing ->
        -- no options for such task, so allowed, by default...
        pure Allowed
      Just taskOptions -> do
        allClientWindowsContainer <- Ref.read allClients.windows
        -- there are options for task, try to find such client...
        case getClientWindows clientId allClientWindowsContainer of
          Nothing ->
            -- no such client...
            if getClientsNumber allClientWindowsContainer > options.maxClients then do
              -- no such client and no room to add it...
              let retryAfter = calcRetryAfterWhenClientsExceeded
                                 allClientWindowsContainer
                                 options.windowSize
                                 now
              pure $ ClientsExceeded retryAfter
            else do
              -- no such client but there is room to create one...
              insertClientWindows allClients clientId taskId now
              pure Allowed
          Just client -> do
            let clientWindowsContainer = client.windows
            -- the client exists, find such task...
            case getTaskWindow taskId clientWindowsContainer of
              Nothing ->
                -- no such task before called...
                if getTasksNumber clientWindowsContainer > options.maxTasks then do
                  -- no such task and no room to add it...
                  let retryAfter
                        = calcRetryAfterWhenTasksExceeded
                            clientWindowsContainer
                            options.windowSize
                            now
                  pure $ TasksExceeded clientId retryAfter
                else do
                  -- no such task but there is room to create it...
                  insertTaskWindow allClients clientId taskId now
                  pure Allowed
              Just taskWindow@(Window w) ->
                -- such task exists...
                if w.count + 1 > taskOptions.maxCount then do
                  -- task calls exceeded...
                  let retryAfter
                        = calcRetryAfterWhenTaskExceeded
                            taskWindow
                            options.windowSize
                            now
                  pure $ TaskExceeded taskId retryAfter
                else do
                  -- can be called, increment counter...
                  incrementClientTask allClients clientId taskId
                  pure Allowed
