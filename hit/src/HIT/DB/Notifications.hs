{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}

module HIT.DB.Notifications
  ( createNotification,
    listNotifications,
    updateNotificationStatus,
  )
where

import Data.Functor.Identity (Identity)
import Data.Text (Text)
import Data.Time (UTCTime, getCurrentTime)
import Data.UUID (UUID)
import Data.UUID.V4 qualified as UUIDv4
import Database.Beam
import Database.Beam.Postgres (runBeamPostgres)
import Database.PostgreSQL.Simple (Connection)

import HIT.DB.Habits (getHabit)
import HIT.DB.Schema
  ( NotificationT (..),
    hitDb,
    notifications,
  )
import HIT.Types.Deadline (DeadlineJson)
import HIT.Types.Interval (Interval (Daily, Weekly), IntervalTag)

createNotification
  :: Connection
  -> Text
  -> Maybe UUID
  -> Text
  -> Text
  -> UTCTime
  -> IO (Maybe (NotificationT Identity))
createNotification conn uid mHabitId title_ message_ scheduled = do
  habitExists <- case mHabitId of
    Nothing -> pure True
    Just hid -> do
      daily <- getHabit @'Daily conn uid hid
      weekly <- getHabit @'Weekly conn uid hid
      pure (maybe False (const True) daily
            || maybe False (const True) weekly)

  if not habitExists
    then pure Nothing
    else do
      now <- getCurrentTime
      nid <- UUIDv4.nextRandom

      let notification =
            Notification
              nid
              uid
              mHabitId
              title_
              message_
              scheduled
              Nothing
              "pending"
              now
              now

      runBeamPostgres conn $
        runInsert $
          insert (notifications hitDb) $
            insertValues [notification]

      pure (Just notification)

listNotifications
  :: Connection
  -> Text
  -> IO [NotificationT Identity]
listNotifications conn uid =
  runBeamPostgres conn $
    runSelectReturningList $
      select $ do
        n <- all_ (notifications hitDb)
        guard_ (notificationUserId n ==. val_ uid)
        pure n


updateNotificationStatus
  :: Connection
  -> Text
  -> UUID
  -> Text
  -> IO (Maybe (NotificationT Identity))
updateNotificationStatus conn uid nid newStatus = do
  existing <-
    runBeamPostgres conn $
      runSelectReturningOne $
        select $ do
          n <- all_ (notifications hitDb)
          guard_
            ( notificationId n ==. val_ nid
                &&. notificationUserId n ==. val_ uid
            )
          pure n

  case existing of
    Nothing -> pure Nothing

    Just _ -> do
      now <- getCurrentTime

      let newSentAt =
            if newStatus == "sent"
              then Just now
              else Nothing

      runBeamPostgres conn $
        runUpdate $
          update
            (notifications hitDb)
            (\n ->
                mconcat
                  [ notificationStatus n <-. val_ newStatus,
                    notificationSentAt n <-. val_ newSentAt
                  ]
            )
            (\n ->
                notificationId n ==. val_ nid
                  &&. notificationUserId n ==. val_ uid
            )

      runBeamPostgres conn $
        runSelectReturningOne $
          select $ do
            n <- all_ (notifications hitDb)
            guard_
              ( notificationId n ==. val_ nid
                  &&. notificationUserId n ==. val_ uid
              )
            pure n
