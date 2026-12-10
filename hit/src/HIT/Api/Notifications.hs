{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

module HIT.Api.Notifications where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Servant

data CreateNotificationRequest = CreateNotificationRequest
  { habitId :: Maybe Text,
    title :: Text,
    message :: Text,
    scheduledAt :: UTCTime
  }
  deriving (Show, Eq, Generic)

instance FromJSON CreateNotificationRequest
instance ToJSON CreateNotificationRequest

data NotificationResponse = NotificationResponse
  { id :: Text,
    habitId :: Maybe Text,
    title :: Text,
    message :: Text,
    scheduledAt :: UTCTime,
    sentAt :: Maybe UTCTime,
    status :: Text,
    createdAt :: UTCTime,
    modifiedAt :: UTCTime
  }
  deriving (Show, Eq, Generic)

instance FromJSON NotificationResponse
instance ToJSON NotificationResponse

data UpdateNotificationStatusRequest = UpdateNotificationStatusRequest
  { newStatus :: Text
  }
  deriving (Show, Eq, Generic)

instance FromJSON UpdateNotificationStatusRequest
instance ToJSON UpdateNotificationStatusRequest

type NotificationsApi =
  Get '[JSON] [NotificationResponse]
    :<|> ReqBody '[JSON] CreateNotificationRequest
      :> Post '[JSON] NotificationResponse
    :<|> "status"
      :> Capture "notificationId" Text
      :> ReqBody '[JSON] UpdateNotificationStatusRequest
      :> Put '[JSON] NotificationResponse
