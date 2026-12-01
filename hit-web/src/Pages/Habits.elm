
module Pages.Habits exposing (Model, Msg, page)

import Api
import Api.Goals
import Api.Habits
import Effect exposing (Effect)
import Html exposing (Html, button, div, h2, h3, input, label, option, p, select, text)
import Html.Attributes exposing (class, placeholder, type_, value)
import Html.Events exposing (onClick, onInput)
import Json.Encode as Encode
import Layouts
import Page exposing (Page)
import Route exposing (Route)
import Shared
import Http
import View exposing (View)


type alias Model =
    { habits : Api.Data (List Api.Habits.Habit)
    , goals : Api.Data (List Api.Goals.Goal)
    , token : Maybe String
    , interval : String
    , name : String
    , description : String
    , selectedGoalId : String
    , message : String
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
            , goals = Api.Loading
            , token = shared.token
            , interval = "daily"
            , name = ""
            , description = ""
            , selectedGoalId = ""
            , message = ""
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
                    (Api.Goals.listGoals
                        { token = token
                        , onResponse = GoalsResponse
                        }
                    )
                ]
            )

        Nothing ->
            ( initialModel, Effect.none )


type Msg
    = HabitsResponse (Result Http.Error (List Api.Habits.Habit))
    | GoalsResponse (Result Http.Error (List Api.Goals.Goal))
    | NameChanged String
    | DescriptionChanged String
    | GoalSelected String
    | SelectDaily
    | SelectWeekly
    | CreateHabit
    | HabitCreated (Result Http.Error Api.Habits.Habit)


update : Msg -> Model -> ( Model, Effect Msg )
update msg model =
    case msg of
        HabitsResponse (Ok habits) ->
            ( { model | habits = Api.Success habits }, Effect.none )

        HabitsResponse (Err error) ->
            ( { model | habits = Api.Failure error }, Effect.none )

        GoalsResponse (Ok goals) ->
            ( { model | goals = Api.Success goals }, Effect.none )

        GoalsResponse (Err error) ->
            ( { model | goals = Api.Failure error }, Effect.none )

        NameChanged name ->
            ( { model | name = name, message = "" }, Effect.none )

        DescriptionChanged description ->
            ( { model | description = description }, Effect.none )

        GoalSelected goalId ->
            ( { model | selectedGoalId = goalId }, Effect.none )

        SelectDaily ->
            ( { model | interval = "daily" }, Effect.none )

        SelectWeekly ->
            ( { model | interval = "weekly" }, Effect.none )

        CreateHabit ->
            case ( model.token, model.selectedGoalId ) of
                ( Just token, goalId ) ->
                    if String.isEmpty (String.trim model.name) then
                        ( { model | message = "Please enter a habit name." }
                        , Effect.none
                        )

                    else if String.isEmpty goalId then
                        ( { model | message = "Please select a goal." }
                        , Effect.none
                        )

                    else
                        ( { model | message = "Saving habit..." }
                        , Effect.sendCmd
                            (Api.Habits.createHabit
                                { token = token
                                , interval = model.interval
                                , name = String.trim model.name
                                , description =
                                    if String.isEmpty (String.trim model.description) then
                                        Nothing
                                    else
                                        Just (String.trim model.description)
                                , sort = Encode.int 0
                                , rate = "1/1"
                                , deadline =
                                    if model.interval == "daily" then
                                        Encode.list Encode.int [ 9, 17 ]
                                    else
                                        Encode.object
                                            [ ( "monday", Encode.list Encode.int [ 9, 17 ] )
                                            , ( "tuesday", Encode.list Encode.int [ 9, 17 ] )
                                            , ( "wednesday", Encode.list Encode.int [ 9, 17 ] )
                                            , ( "thursday", Encode.list Encode.int [ 9, 17 ] )
                                            , ( "friday", Encode.list Encode.int [ 9, 17 ] )
                                            , ( "saturday", Encode.list Encode.int [ 9, 17 ] )
                                            , ( "sunday", Encode.list Encode.int [ 9, 17 ] )
                                            ]
                                , goalIds = [ goalId ]
                                , onResponse = HabitCreated
                                }
                            )
                        )

                _ ->
                    ( { model | message = "Please log in before creating a habit." }
                    , Effect.none
                    )

        HabitCreated (Ok _) ->
            case model.token of
                Just token ->
                    ( { model
                        | name = ""
                        , description = ""
                        , message = "Habit created successfully!"
                      }
                    , Effect.sendCmd
                        (Api.Habits.listHabits
                            { token = token
                            , onResponse = HabitsResponse
                            }
                        )
                    )

                Nothing ->
                    ( { model | message = "Habit created, but no login token was found." }
                    , Effect.none
                    )

        HabitCreated (Err error) ->
            ( { model | message = "Could not create habit: " ++ Api.errorToString error }
            , Effect.none
            )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.none


view : Model -> View Msg
view model =
    { title = "My Habits"
    , body =
        [ div [ class "habits-page" ]
            [ h2 [] [ text "My Habits" ]

            , div [ class "habit-tabs" ]
                [ button [ type_ "button", onClick SelectDaily ]
                    [ text
                        (if model.interval == "daily" then
                            "✓ Daily"
                         else
                            "Daily"
                        )
                    ]
                , button [ type_ "button", onClick SelectWeekly ]
                    [ text
                        (if model.interval == "weekly" then
                            "✓ Weekly"
                         else
                            "Weekly"
                        )
                    ]
                ]

            , h3 [] [ text "Create a habit" ]

            , div []
                [ label [] [ text "Habit name" ]
                , input
                    [ type_ "text"
                    , placeholder "e.g. Morning exercise"
                    , value model.name
                    , onInput NameChanged
                    ]
                    []
                ]

            , div []
                [ label [] [ text "Description" ]
                , input
                    [ type_ "text"
                    , placeholder "Describe your habit"
                    , value model.description
                    , onInput DescriptionChanged
                    ]
                    []
                ]

            , div []
                [ label [] [ text "Link to a goal" ]
                , case model.goals of
                    Api.Loading ->
                        p [] [ text "Loading goals..." ]

                    Api.Failure error ->
                        p [] [ text ("Could not load goals: " ++ Api.errorToString error) ]

                    Api.Success goals ->
                        select
                            [ value model.selectedGoalId
                            , onInput GoalSelected
                            ]
                            (option [ Html.Attributes.value "" ] [ text "Select a goal" ]
                                :: List.map
                                    (\goal ->
                                        option
                                            [ Html.Attributes.value goal.id ]
                                            [ text goal.name ]
                                    )
                                    goals
                            )
                ]

            , button [ type_ "button", onClick CreateHabit ]
                [ text "Save Habit" ]

            , p [] [ text model.message ]

            , h3 [] [ text "Your habits" ]

            , case model.habits of
                Api.Loading ->
                    p [] [ text "Loading habits..." ]

                Api.Failure error ->
                    p [] [ text ("Could not load habits: " ++ Api.errorToString error) ]

                Api.Success habits ->
                    if List.isEmpty habits then
                        p [] [ text "No habits found. Create your first habit above." ]
                    else
                        div [ class "habit-list" ]
                            (List.map
                                (\habit ->
                                    div [ class "habit-item" ]
                                        [ h3 [] [ text habit.name ]
                                        , p []
                                            [ text
                                                ("Type: "
                                                    ++ habit.interval
                                                )
                                            ]
                                        , p []
                                            [ text
                                                (Maybe.withDefault "" habit.description)
                                            ]
                                        , p []
                                            [ text
                                                ("Rate: " ++ habit.rate)
                                            ]
                                        ]
                                )
                                habits
                            )
            ]
        ]
    }
