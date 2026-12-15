{- |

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
import Data.Functor (map)
import Data.Foldable as Foldable
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Traversable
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


data Window = Window
  {
    start :: Common.Millisec
  , count :: Int
  }


type ClientWindowsContainer = Map.Map TaskId Window
type ClientWindows =
  {
    windows :: Ref.Ref ClientWindowsContainer
  }
type AllClientWindowsContainer = Map.Map Common.ClientId ClientWindows
type AllClientWindows =
  {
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

incTaskCalls :: Window -> Window
incTaskCalls (Window w) = Window $ w { count = w.count + 1 }

newClientWindows
  :: AllClientWindows
  -> Common.ClientId
  -> TaskId
  -> Common.Millisec
  -> Effect Unit
newClientWindows allClients clientId taskId now = do
  clientWindowsContainer <- Ref.new $ Map.singleton taskId $ mkTaskWindow now
  let clientWindows = { windows: clientWindowsContainer }
  Ref.modify_ (Map.insert clientId clientWindows) allClients.windows

newTaskWindow
  :: ClientWindows
  -> TaskId
  -> Common.Millisec
  -> Effect Unit
newTaskWindow clientWindows taskId now = do
  Ref.modify_ (Map.insert taskId $ mkTaskWindow now) clientWindows.windows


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


calcRetryAfterWhenClientsExceeded
  :: AllClientWindowsContainer
  -> Common.Millisec
  -> Common.Millisec
  -> Effect RetryAfter
calcRetryAfterWhenClientsExceeded allClientWindowsContainer windowSize now = do
  allClientWindows :: List.List (Map.Map TaskId Window)
    <- sequence
    $ map (Ref.read <<< _.windows)
    $ Map.values allClientWindowsContainer
  let (remainsToLastTaskOfAllClients :: List.List Common.Millisec)
        = List.catMaybes
        $ map (\cwc -> remainsToLastTask cwc windowSize now) allClientWindows
      (mbRetryAfter :: Maybe Common.Millisec)
        = Foldable.minimum remainsToLastTaskOfAllClients
  pure $ Common.millisecToSec $ fromMaybe windowSize mbRetryAfter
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


calcRetryAfterWhenTasksExceeded
  :: ClientWindowsContainer
  -> Common.Millisec
  -> Common.Millisec
  -> RetryAfter
calcRetryAfterWhenTasksExceeded clientWindowsContainer windowSize now =
  Common.millisecToSec
  $ fromMaybe windowSize
  $ remainsToEarliestTask clientWindowsContainer windowSize now


calcRetryAfterWhenTaskExceeded
  :: Window
  -> Common.Millisec
  -> Common.Millisec
  -> RetryAfter
calcRetryAfterWhenTaskExceeded (Window w) windowSize now =
  Common.millisecToSec
  $ fromMaybe windowSize
  $ remainsToWindow windowSize w.start now


removeOutdatedClientWindows
  :: ClientWindows
  -> Common.Millisec
  -> Common.Millisec
  -> Effect Unit
removeOutdatedClientWindows client windowSize now = do
  Ref.modify_ (Map.mapMaybe removeOutdated) client.windows
  where
    removeOutdated (Window w)|now - w.start > windowSize = Nothing
                             |otherwise = Just $ Window w

removeOutdatedWindowsAndClients
  :: AllClientWindows
  -> Common.Millisec
  -> Common.Millisec
  -> Effect Unit
removeOutdatedWindowsAndClients allClients windowSize now = do
  allClientWindowsContainer <- Ref.read allClients.windows
  sequence_
    $ map (\clientWindows -> removeOutdatedClientWindows clientWindows windowSize now)
    $ Map.values allClientWindowsContainer
  Ref.modify_
    (?_)
    allClients.windows

-- |The result of try to call a function
data Decision
  = Allowed
  | TaskExceeded TaskId Common.RetryAfter
  -- |Too many tasks: see `maxTasks`
  | TasksExceeded Common.ClientId Common.RetryAfter
  -- |Too many clients: see `maxClients`
  | ClientsExceeded Common.RetryAfter
  -- | ClientExceeded Common.ClientId Common.RetryAfter


type WindowOptions =
  {
    maxCount :: Int
  }


type Options =
  {
    maxClients     :: Int
  , maxTasks       :: Int
  , noRestrictions :: Boolean
  , windowSize     :: Common.Millisec
  , taskOptions    :: Map.Map TaskId WindowOptions
  }


isAllowed
  :: Options
  -> AllClientWindows
  -> Common.ClientId
  -> TaskId
  -> Common.Millisec
  -> Effect Decision
isAllowed options allClients clientId taskId now = do
  if options.noRestrictions then pure Allowed
  else
    -- TODO remove stale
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
              retryAfter <- calcRetryAfterWhenClientsExceeded
                              allClientWindowsContainer
                              options.windowSize
                              now
              pure $ ClientsExceeded retryAfter
            else do
              -- no such client but there is room to create one...
              newClientWindows allClients clientId taskId now
              pure Allowed
          Just client -> do
            clientWindowsContainer <- Ref.read client.windows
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
                  newTaskWindow client taskId now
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
                  Ref.modify_
                    (Map.update (Just <<< incTaskCalls) taskId)
                    client.windows
                  pure Allowed
