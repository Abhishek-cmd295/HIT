{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE OverloadedStrings #-}

module HIT.Handlers.Habits
  ( habitsServer,
    HabitsApi,
  )
where

import Control.Exception (throwIO)
import Control.Monad (unless)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString.Lazy.Char8 qualified as LBS
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUIDv4
import Database.Beam (Identity)
import Database.PostgreSQL.Simple (Connection)
import HIT.Api.Habits
  ( CreateHabitLogRequest (..),
    CreateHabitRequest (..),
    HabitActivityApi,
    HabitDeadline (..),
    HabitLogResponse (..),
    HabitResponse (..),
    HabitView (..),
    HabitsApi,
    UpdateHabitRequest (..),
  )
import HIT.Crud (CrudResource (..), crudServerTc)
import HIT.DB
  ( createHabit,
    createHabitLog,
    deleteHabit,
    ensureGoalsBelongToUser,
    getHabitWithGoals,
    listHabitLogs,
    listHabitsWithGoals,
    updateHabit,
  )
import HIT.DB.Schema (HabitLogT (..), HabitTableSelector)
import HIT.Types.Deadline (DeadlineJson)
import HIT.Types.Habit qualified as Habit (HabitT (..))
import HIT.Types.Interval (Interval (Daily, Weekly), IntervalTag (..))
import HIT.Types.User (User)
import HIT.Types.User qualified as User (UserT (..))
import Servant
import Prelude hiding (id, read)

habitsServer :: Connection -> User -> Server HabitsApi
habitsServer conn user =
  listHabitsHandler conn user
    :<|> habitActivityServer conn user
    :<|> crudServerTc (HabitsResource @'Daily conn) user
    :<|> crudServerTc (HabitsResource @'Weekly conn) user

listHabitsHandler :: Connection -> User -> Maybe Interval -> Handler [HabitView]
listHabitsHandler conn user mInterval = do
  let uid = User.id user
  case mInterval of
    Just Daily -> liftIO $ map (uncurry toHabitViewDaily) <$> listHabitsWithGoals @'Daily conn uid
    Just Weekly -> liftIO $ map (uncurry toHabitViewWeekly) <$> listHabitsWithGoals @'Weekly conn uid
    Nothing -> do
      daily <- liftIO $ map (uncurry toHabitViewDaily) <$> listHabitsWithGoals @'Daily conn uid
      weekly <- liftIO $ map (uncurry toHabitViewWeekly) <$> listHabitsWithGoals @'Weekly conn uid
      pure (daily <> weekly)


habitActivityServer :: Connection -> User -> Text -> Server HabitActivityApi
habitActivityServer conn user habitIdText =
  createHabitLogHandler conn user habitIdText
    :<|> listHabitLogsHandler conn user habitIdText


createHabitLogHandler
  :: Connection
  -> User
  -> Text
  -> CreateHabitLogRequest
  -> Handler HabitLogResponse
createHabitLogHandler conn user habitIdText (CreateHabitLogRequest logStatus logNotes) = do
  hid <- parseHabitId habitIdText

  unless (logStatus == "completed" || logStatus == "pending" || logStatus == "skipped") $
    throwError err400 {errBody = LBS.pack "Status must be completed ,  pending or skipped"}

  result <- liftIO $
    createHabitLog conn (User.id user) hid logStatus logNotes

  case result of
    Nothing ->
      throwError err404 {errBody = LBS.pack "Habit not found"}

    Just logEntry ->
      pure (toHabitLogResponse logEntry)


listHabitLogsHandler
  :: Connection
  -> User
  -> Text
  -> Handler [HabitLogResponse]
listHabitLogsHandler conn user habitIdText = do
  hid <- parseHabitId habitIdText

  result <- liftIO $
    listHabitLogs conn (User.id user) hid

  case result of
    Nothing ->
      throwError err404 {errBody = LBS.pack "Habit not found"}

    Just logs ->
      pure (map toHabitLogResponse logs)


parseHabitId :: Text -> Handler UUID
parseHabitId text =
  case UUID.fromText text of
    Nothing ->
      throwError err400 {errBody = LBS.pack "Invalid habit id"}
    Just hid ->
      pure hid


toHabitLogResponse :: HabitLogT Identity -> HabitLogResponse
toHabitLogResponse (HabitLog logId _ hid completedAt logStatus logNotes _) =
  HabitLogResponse
    (UUID.toText logId)
    (UUID.toText hid)
    logStatus
    logNotes
    completedAt

newtype HabitsResource (p :: Interval) = HabitsResource Connection

instance (HabitTableSelector p, IntervalTag p, DeadlineJson p) => CrudResource (HabitsResource p) where
  type Label (HabitsResource p) = "habitId"
  type InternalId (HabitsResource p) = UUID
  type CreateReq (HabitsResource p) = CreateHabitRequest p
  type UpdateReq (HabitsResource p) = UpdateHabitRequest p
  type Resp (HabitsResource p) = HabitResponse p

  parseId _ = UUID.fromText

  list (HabitsResource conn) u = do
    map toHabitResponseWithGoals <$> listHabitsWithGoals @p conn (User.id u)

  create (HabitsResource conn) u (CreateHabitRequest hname hdesc hsort hrate hdeadline goalIdsText) = do
    goalIds <- parseGoalIds goalIdsText
    ensureValidGoals conn (User.id u) goalIds
    hid <- liftIO UUIDv4.nextRandom
    habit <- liftIO $ createHabit @p conn hid (User.id u) hname hdesc hsort hrate hdeadline goalIds
    pure (toHabitResponseWithGoals (habit, NE.toList goalIds))

  read (HabitsResource conn) u hid =
    fmap toHabitResponseWithGoals <$> getHabitWithGoals @p conn (User.id u) hid

  update (HabitsResource conn) u hid (UpdateHabitRequest hname hdesc hsort hrate hdeadline goalIdsText) = do
    goalIds <- parseGoalIds goalIdsText
    ensureValidGoals conn (User.id u) goalIds
    fmap (toHabitResponseWithGoals . (,NE.toList goalIds)) <$> updateHabit @p conn (User.id u) hid hname hdesc hsort hrate hdeadline goalIds

  delete (HabitsResource conn) u =
    deleteHabit @p Proxy conn (User.id u)

toHabitViewDaily :: Habit.HabitT 'Daily Identity -> [UUID] -> HabitView
toHabitViewDaily (Habit.Habit hid _ hname hdesc _ hsort hrate hdeadline createdAt modifiedAt) goalIds =
  HabitView (UUID.toText hid) Daily hname hdesc hsort hrate (DailyDeadline hdeadline) (map UUID.toText goalIds) createdAt modifiedAt

toHabitViewWeekly :: Habit.HabitT 'Weekly Identity -> [UUID] -> HabitView
toHabitViewWeekly (Habit.Habit hid _ hname hdesc _ hsort hrate hdeadline createdAt modifiedAt) goalIds =
  HabitView (UUID.toText hid) Weekly hname hdesc hsort hrate (WeeklyDeadline hdeadline) (map UUID.toText goalIds) createdAt modifiedAt

toHabitResponseWithGoals :: forall p. (HabitTableSelector p, IntervalTag p) => (Habit.HabitT p Identity, [UUID]) -> HabitResponse p
toHabitResponseWithGoals (Habit.Habit hid _ hname hdesc _ hsort hrate hdeadline createdAt modifiedAt, goalIds) =
  HabitResponse
    (UUID.toText hid)
    (intervalVal (Proxy @p))
    hname
    hdesc
    hsort
    hrate
    hdeadline
    (map UUID.toText goalIds)
    createdAt
    modifiedAt

parseGoalIds :: NonEmpty Text -> IO (NonEmpty UUID)
parseGoalIds ids = case traverse UUID.fromText ids of
  Nothing -> throwIO err400 {errBody = LBS.pack "Invalid goal id"}
  Just parsed -> pure parsed

ensureValidGoals :: Connection -> Text -> NonEmpty UUID -> IO ()
ensureValidGoals conn uid goalIds = do
  ok <- ensureGoalsBelongToUser conn uid goalIds
  unless ok $ throwIO err400 {errBody = LBS.pack "goalIds must be non-empty and belong to the current user"}
