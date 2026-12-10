
{-# LANGUAGE OverloadedStrings #-}

module HIT.Handlers.Notifications
  ( notificationsServer,
  )
where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Functor.Identity (Identity)
import Data.Text (Text)
import Data.UUID qualified as UUID
import Database.PostgreSQL.Simple (Connection)
import HIT.Api.Notifications
import HIT.DB.Notifications
import HIT.DB.Schema (NotificationT (..))
import HIT.Types.User (User)
import HIT.Types.User qualified as User
import Servant

notificationsServer :: Connection -> User -> Server NotificationsApi
notificationsServer conn user =
  listHandler
    :<|> createHandler
    :<|> updateStatusHandler
  where
    uid =
      case user of
        User.User userId _ _ _ _ _ -> userId

    listHandler = do
      records <- liftIO (listNotifications conn uid)
      pure (map toResponse records)

    createHandler request = do
      let CreateNotificationRequest mHabitId title_ message_ scheduled =
            request

      parsedHabitId <- case mHabitId of
        Nothing -> pure Nothing
        Just value ->
          case UUID.fromText value of
            Nothing ->
              throwError (err400 {errBody = "Invalid habit ID"})
            Just hid -> pure (Just hid)

      result <-
        liftIO $
          createNotification
            conn
            uid
            parsedHabitId
            title_
            message_
            scheduled

      case result of
        Nothing ->
          throwError
            (err400 {errBody = "Habit does not belong to this user"})
        Just record ->
          pure (toResponse record)

    updateStatusHandler notificationIdText request = do
      notificationId <- case UUID.fromText notificationIdText of
        Nothing ->
          throwError (err400 {errBody = "Invalid notification ID"})
        Just nid ->
          pure nid

      let UpdateNotificationStatusRequest newStatus_ = request

      unless (newStatus_ == "pending" || newStatus_ == "sent") $
        throwError
          (err400 {errBody = "Status must be pending or sent"})

      result <-
        liftIO $
          updateNotificationStatus
            conn
            uid
            notificationId
            newStatus_

      case result of
        Nothing ->
          throwError
            (err404 {errBody = "Notification not found"})
        Just record ->
          pure (toResponse record)

toResponse :: NotificationT Identity -> NotificationResponse
toResponse n =
  NotificationResponse
    (UUID.toText (notificationId n))
    (UUID.toText <$> notificationHabitId n)
    (notificationTitle n)
    (notificationMessage n)
    (notificationScheduledAt n)
    (notificationSentAt n)
    (notificationStatus n)
    (notificationCreatedAt n)
    (notificationModifiedAt n)
