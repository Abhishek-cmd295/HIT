
module Api.Habits exposing
    ( Habit
    , HabitLog
    , createHabit
    , createHabitLog
    , listHabitLogs
    , listHabits
    , habitDecoder
    )

import Api
import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type alias Habit =
    { id : String
    , interval : String
    , name : String
    , description : Maybe String
    , sort : Decode.Value
    , rate : String
    , deadline : Decode.Value
    , goalIds : List String
    , createdAt : String
    , modifiedAt : String
    }


habitDecoder : Decoder Habit
habitDecoder =
    Decode.map8
        (\id_ interval_ name_ description_ sort_ rate_ deadline_ goalIds_ ->
            { id = id_
            , interval = interval_
            , name = name_
            , description = description_
            , sort = sort_
            , rate = rate_
            , deadline = deadline_
            , goalIds = goalIds_
            , createdAt = ""
            , modifiedAt = ""
            }
        )
        (Decode.field "id" Decode.string)
        (Decode.field "interval" Decode.string)
        (Decode.field "name" Decode.string)
        (Decode.field "description" (Decode.nullable Decode.string))
        (Decode.field "sort" Decode.value)
        (Decode.field "rate" Decode.string)
        (Decode.field "deadline" Decode.value)
        (Decode.field "goalIds" (Decode.list Decode.string))
        |> Decode.andThen
            (\habit ->
                Decode.map2
                    (\createdAt modifiedAt ->
                        { habit
                            | createdAt = createdAt
                            , modifiedAt = modifiedAt
                        }
                    )
                    (Decode.field "createdAt" Decode.string)
                    (Decode.field "modifiedAt" Decode.string)
            )



listHabits :
    { token : String
    , onResponse : Result Http.Error (List Habit) -> msg
    }
    -> Cmd msg
listHabits { token, onResponse } =
    Http.request
        { method = "GET"
        , headers =
            [ Http.header "Authorization" ("Bearer " ++ token) ]
        , url = Api.apiUrl "/habits"
        , body = Http.emptyBody
        , expect = Http.expectJson onResponse (Decode.list habitDecoder)
        , timeout = Nothing
        , tracker = Nothing
        }


createHabit :
    { token : String
    , interval : String
    , name : String
    , description : Maybe String
    , sort : Encode.Value
    , rate : String
    , deadline : Encode.Value
    , goalIds : List String
    , onResponse : Result Http.Error Habit -> msg
    }
    -> Cmd msg
createHabit
    { token, interval, name, description, sort, rate, deadline, goalIds, onResponse } =
    Http.request
        { method = "POST"
        , headers =
            [ Http.header "Authorization" ("Bearer " ++ token) ]
        , url = Api.apiUrl ("/habits/" ++ interval)
        , body =
            Http.jsonBody <|
                Encode.object
                    [ ( "name", Encode.string name )
                    , ( "description"
                      , Maybe.withDefault Encode.null (Maybe.map Encode.string description)
                      )
                    , ( "sort", sort )
                    , ( "rate", Encode.string rate )
                    , ( "deadline", deadline )
                    , ( "goalIds", Encode.list Encode.string goalIds )
                    ]
        , expect = Http.expectJson onResponse habitDecoder
        , timeout = Nothing
        , tracker = Nothing
        }


type alias HabitLog =
    { id : String
    , habitId : String
    , status : String
    , notes : Maybe String
    , completedAt : String
    }


habitLogDecoder : Decoder HabitLog
habitLogDecoder =
    Decode.map5 HabitLog
        (Decode.field "id" Decode.string)
        (Decode.field "habitId" Decode.string)
        (Decode.field "status" Decode.string)
        (Decode.field "notes" (Decode.nullable Decode.string))
        (Decode.field "completedAt" Decode.string)


createHabitLog :
    { token : String
    , habitId : String
    , status : String
    , notes : Maybe String
    , onResponse : Result Http.Error HabitLog -> msg
    }
    -> Cmd msg
createHabitLog { token, habitId, status, notes, onResponse } =
    Http.request
        { method = "POST"
        , headers =
            [ Http.header "Authorization" ("Bearer " ++ token) ]
        , url = Api.apiUrl ("/habits/activity/" ++ habitId)
        , body =
            Http.jsonBody <|
                Encode.object
                    [ ( "status", Encode.string status )
                    , ( "notes"
                      , Maybe.withDefault Encode.null (Maybe.map Encode.string notes)
                      )
                    ]
        , expect = Http.expectJson onResponse habitLogDecoder
        , timeout = Nothing
        , tracker = Nothing
        }


listHabitLogs :
    { token : String
    , habitId : String
    , onResponse : Result Http.Error (List HabitLog) -> msg
    }
    -> Cmd msg
listHabitLogs { token, habitId, onResponse } =
    Http.request
        { method = "GET"
        , headers =
            [ Http.header "Authorization" ("Bearer " ++ token) ]
        , url = Api.apiUrl ("/habits/activity/" ++ habitId)
        , body = Http.emptyBody
        , expect = Http.expectJson onResponse (Decode.list habitLogDecoder)
        , timeout = Nothing
        , tracker = Nothing
        }
