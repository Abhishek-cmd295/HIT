module Api.Notifications exposing
    ( Notification
    , createNotification
    , listNotifications
    , notificationDecoder
    , updateNotificationStatus
    )

import Api
import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type alias Notification =
    { id : String
    , habitId : Maybe String
    , title : String
    , message : String
    , scheduledAt : String
    , sentAt : Maybe String
    , status : String
    , createdAt : String
    , modifiedAt : String
    }


notificationDecoder : Decoder Notification
notificationDecoder =
    Decode.map8
        (\id habitId title message scheduledAt sentAt status createdAt ->
            { id = id
            , habitId = habitId
            , title = title
            , message = message
            , scheduledAt = scheduledAt
            , sentAt = sentAt
            , status = status
            , createdAt = createdAt
            , modifiedAt = ""
            }
        )
        (Decode.field "id" Decode.string)
        (Decode.field "habitId" (Decode.nullable Decode.string))
        (Decode.field "title" Decode.string)
        (Decode.field "message" Decode.string)
        (Decode.field "scheduledAt" Decode.string)
        (Decode.field "sentAt" (Decode.nullable Decode.string))
        (Decode.field "status" Decode.string)
        (Decode.field "createdAt" Decode.string)
        |> Decode.andThen
            (\notification ->
                Decode.map
                    (\modifiedAt ->
                        { notification | modifiedAt = modifiedAt }
                    )
                    (Decode.field "modifiedAt" Decode.string)
            )


listNotifications :
    { token : String
    , onResponse : Result Http.Error (List Notification) -> msg
    }
    -> Cmd msg
listNotifications { token, onResponse } =
    Http.request
        { method = "GET"
        , headers =
            [ Http.header "Authorization" ("Bearer " ++ token) ]
        , url = Api.apiUrl "/notifications"
        , body = Http.emptyBody
        , expect = Http.expectJson onResponse (Decode.list notificationDecoder)
        , timeout = Nothing
        , tracker = Nothing
        }


createNotification :
    { token : String
    , habitId : Maybe String
    , title : String
    , message : String
    , scheduledAt : String
    , onResponse : Result Http.Error Notification -> msg
    }
    -> Cmd msg
createNotification { token, habitId, title, message, scheduledAt, onResponse } =
    Http.request
        { method = "POST"
        , headers =
            [ Http.header "Authorization" ("Bearer " ++ token) ]
        , url = Api.apiUrl "/notifications"
        , body =
            Http.jsonBody <|
                Encode.object
                    [ ( "habitId"
                      , Maybe.withDefault Encode.null
                            (Maybe.map Encode.string habitId)
                      )
                    , ( "title", Encode.string title )
                    , ( "message", Encode.string message )
                    , ( "scheduledAt", Encode.string scheduledAt )
                    ]
        , expect = Http.expectJson onResponse notificationDecoder
        , timeout = Nothing
        , tracker = Nothing
        }


updateNotificationStatus :
    { token : String
    , notificationId : String
    , status : String
    , onResponse : Result Http.Error Notification -> msg
    }
    -> Cmd msg
updateNotificationStatus { token, notificationId, status, onResponse } =
    Http.request
        { method = "PUT"
        , headers =
            [ Http.header "Authorization" ("Bearer " ++ token) ]
        , url =
            Api.apiUrl
                ("/notifications/status/" ++ notificationId)
        , body =
            Http.jsonBody <|
                Encode.object
                    [ ( "newStatus", Encode.string status ) ]
        , expect = Http.expectJson onResponse notificationDecoder
        , timeout = Nothing
        , tracker = Nothing
        }
