module Pages.Notifications exposing (Model, Msg, page)

import Api
import Api.Habits
import Api.Notifications as Notifications
import Effect exposing (Effect)
import Html exposing (Html, button, div, h2, h3, input, label, option, p, select, text, textarea)
import Html.Attributes exposing (class, placeholder, type_, value)
import Html.Events exposing (onClick, onInput)
import Http
import Layouts
import Page exposing (Page)
import Route exposing (Route)
import Shared
import View exposing (View)



-- MODEL


type alias Model =
    { habits : Api.Data (List Api.Habits.Habit)
    , notifications : Api.Data (List Notifications.Notification)
    , token : Maybe String
    , selectedHabitId : String
    , title : String
    , message : String
    , scheduledAt : String
    , notice : String
    }


page : Shared.Model -> Route () -> Page Model Msg
page shared _ =
    Page.new
        { init = init shared
        , update = update
        , subscriptions = subscriptions
        , view = view
        }
        |> Page.withLayout (\_ -> Layouts.Default {})


init : Shared.Model -> () -> ( Model, Effect Msg )
init shared _ =
    let
        initialModel =
            { habits = Api.Loading
            , notifications = Api.Loading
            , token = shared.token
            , selectedHabitId = ""
            , title = ""
            , message = ""
            , scheduledAt = ""
            , notice = ""
            }
    in
    case shared.token of
        Just token ->
            ( initialModel
            , Effect.batch
                [ Effect.sendCmd
                    (Api.Habits.listHabits
                        { token = token
                        , onResponse = HabitsResponse
                        }
                    )
                , Effect.sendCmd
                    (Notifications.listNotifications
                        { token = token
                        , onResponse = NotificationsResponse
                        }
                    )
                ]
            )

        Nothing ->
            ( initialModel, Effect.none )



-- MESSAGES


type Msg
    = HabitsResponse (Result Http.Error (List Api.Habits.Habit))
    | NotificationsResponse (Result Http.Error (List Notifications.Notification))
    | HabitSelected String
    | TitleChanged String
    | MessageChanged String
    | ScheduledAtChanged String
    | SaveNotification
    | NotificationCreated (Result Http.Error Notifications.Notification)
    | ChangeStatus String String
    | StatusUpdated (Result Http.Error Notifications.Notification)



-- UPDATE


update : Msg -> Model -> ( Model, Effect Msg )
update msg model =
    case msg of
        HabitsResponse (Ok habits) ->
            ( { model | habits = Api.Success habits }, Effect.none )

        HabitsResponse (Err error) ->
            ( { model | habits = Api.Failure error }, Effect.none )

        NotificationsResponse (Ok notifications) ->
            ( { model | notifications = Api.Success notifications }, Effect.none )

        NotificationsResponse (Err error) ->
            ( { model | notifications = Api.Failure error }, Effect.none )

        HabitSelected habitId ->
            ( { model | selectedHabitId = habitId }, Effect.none )

        TitleChanged title ->
            ( { model | title = title, notice = "" }, Effect.none )

        MessageChanged message ->
            ( { model | message = message }, Effect.none )

        ScheduledAtChanged scheduledAt ->
            ( { model | scheduledAt = scheduledAt }, Effect.none )

        SaveNotification ->
            case model.token of
                Just token ->
                    if String.isEmpty model.selectedHabitId then
                        ( { model | notice = "Please select a habit." }, Effect.none )

                    else if String.isEmpty (String.trim model.title) then
                        ( { model | notice = "Please enter a notification title." }, Effect.none )

                    else if String.isEmpty (String.trim model.message) then
                        ( { model | notice = "Please enter a message." }, Effect.none )

                    else if String.isEmpty model.scheduledAt then
                        ( { model | notice = "Please select a scheduled date and time." }, Effect.none )

                    else
                        ( { model | notice = "Saving notification..." }
                        , Effect.sendCmd
                            (Notifications.createNotification
                                { token = token
                                , habitId = Just model.selectedHabitId
                                , title = String.trim model.title
                                , message = String.trim model.message
                                , scheduledAt = model.scheduledAt ++ ":00Z"
                                , onResponse = NotificationCreated
                                }
                            )
                        )

                Nothing ->
                    ( { model | notice = "Please log in first." }, Effect.none )

        NotificationCreated (Ok _) ->
            case model.token of
                Just token ->
                    ( { model
                        | title = ""
                        , message = ""
                        , scheduledAt = ""
                        , notice = "Notification saved successfully!"
                      }
                    , Effect.sendCmd
                        (Notifications.listNotifications
                            { token = token
                            , onResponse = NotificationsResponse
                            }
                        )
                    )

                Nothing ->
                    ( { model | notice = "Notification saved, but login token is missing." }
                    , Effect.none
                    )

        NotificationCreated (Err error) ->
            ( { model
                | notice = "Could not save notification: " ++ Api.errorToString error
              }
            , Effect.none
            )

        ChangeStatus notificationId newStatus ->
            case model.token of
                Just token ->
                    ( { model | notice = "Updating notification status..." }
                    , Effect.sendCmd
                        (Notifications.updateNotificationStatus
                            { token = token
                            , notificationId = notificationId
                            , status = newStatus
                            , onResponse = StatusUpdated
                            }
                        )
                    )

                Nothing ->
                    ( { model | notice = "Please log in first." }, Effect.none )

        StatusUpdated (Ok _) ->
            case model.token of
                Just token ->
                    ( { model | notice = "Notification status updated successfully!" }
                    , Effect.sendCmd
                        (Notifications.listNotifications
                            { token = token
                            , onResponse = NotificationsResponse
                            }
                        )
                    )

                Nothing ->
                    ( model, Effect.none )

        StatusUpdated (Err error) ->
            ( { model
                | notice = "Could not update notification: " ++ Api.errorToString error
              }
            , Effect.none
            )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.none



-- VIEW


view : Model -> View Msg
view model =
    { title = "My Notifications"
    , body =
        [ div [ class "notifications-page" ]
            [ h2 [] [ text "Notifications" ]
            , h3 [] [ text "Create a notification" ]
            , div []
                [ label [] [ text "Select your habit" ]
                , case model.habits of
                    Api.Loading ->
                        p [] [ text "Loading your habits..." ]

                    Api.Failure error ->
                        p [] [ text ("Could not load habits: " ++ Api.errorToString error) ]

                    Api.Success habits ->
                        select
                            [ value model.selectedHabitId
                            , onInput HabitSelected
                            ]
                            (option [ Html.Attributes.value "" ]
                                [ text "Select a habit" ]
                                :: List.map
                                    (\habit ->
                                        option
                                            [ Html.Attributes.value habit.id ]
                                            [ text (habit.name ++ " (" ++ habit.interval ++ ")") ]
                                    )
                                    habits
                            )
                ]
            , div []
                [ label [] [ text "Notification title" ]
                , input
                    [ type_ "text"
                    , placeholder "e.g. Morning exercise reminder"
                    , value model.title
                    , onInput TitleChanged
                    ]
                    []
                ]
            , div []
                [ label [] [ text "Message" ]
                , textarea
                    [ placeholder "Enter your reminder message"
                    , value model.message
                    , onInput MessageChanged
                    ]
                    []
                ]
            , div []
                [ label [] [ text "Scheduled date and time (UTC)" ]
                , input
                    [ type_ "datetime-local"
                    , value model.scheduledAt
                    , onInput ScheduledAtChanged
                    ]
                    []
                ]
            , button [ type_ "button", onClick SaveNotification ]
                [ text "Save Notification" ]
            , p [] [ text model.notice ]
            , h3 [] [ text "Your notifications" ]
            , case model.notifications of
                Api.Loading ->
                    p [] [ text "Loading notifications..." ]

                Api.Failure error ->
                    p [] [ text ("Could not load notifications: " ++ Api.errorToString error) ]

                Api.Success notifications ->
                    if List.isEmpty notifications then
                        p [] [ text "No notifications found." ]

                    else
                        div [ class "notification-list" ]
                            (List.map
                                (\notification ->
                                    div [ class "notification-item" ]
                                        [ h3 [] [ text notification.title ]
                                        , p [] [ text notification.message ]
                                        , p []
                                            [ text
                                                ("Scheduled: " ++ notification.scheduledAt)
                                            ]
                                        , p []
                                            [ text
                                                ("Status: " ++ String.toUpper notification.status)
                                            ]
                                        , button
                                            [ type_ "button"
                                            , onClick (ChangeStatus notification.id "pending")
                                            ]
                                            [ text "Set Pending" ]
                                        , button
                                            [ type_ "button"
                                            , onClick (ChangeStatus notification.id "sent")
                                            ]
                                            [ text "Set Sent" ]
                                        ]
                                )
                                notifications
                            )
            ]
        ]
    }
