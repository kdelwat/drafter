module API exposing (getDraft, getSetData, getSets)

import Database exposing (Database)
import DraftMeta exposing (DraftMeta)
import Http
import Json.Decode as Decode
import Url.Builder as UrlB


getSets : (Result String (List String) -> msg) -> Cmd msg
getSets onSuccess =
    Http.get
        { url = UrlB.absolute [ "api", "sets" ] []
        , expect =
            Http.expectJson (Result.mapError httpErrorToString >> onSuccess)
                (Decode.field "sets"
                    (Decode.list Decode.string)
                )
        }


getSetData : String -> (Result String ( String, Maybe Database ) -> msg) -> Cmd msg
getSetData setCode onSuccess =
    Http.request
        { method = "GET"
        , headers = []
        , url = UrlB.absolute [ "api", "sets", setCode ] []
        , body = Http.emptyBody
        , expect = Http.expectJson (Result.mapError httpErrorToString >> onSuccess) Database.decoder
        , timeout = Nothing
        , tracker = Just setCode
        }


getDraft : String -> (Result String DraftMeta -> msg) -> Cmd msg
getDraft draftID onSuccess =
    Http.get
        { url = "https://www.17lands.com" ++ UrlB.absolute [ "data", "draft" ] [ UrlB.string "draft_id" draftID ]
        , expect =
            Http.expectJson (Result.mapError httpErrorToString >> onSuccess) DraftMeta.decoder
        }


httpErrorToString : Http.Error -> String
httpErrorToString error =
    case error of
        Http.BadUrl url ->
            "Bad URL: " ++ url

        Http.Timeout ->
            "Timeout"

        Http.NetworkError ->
            "Network error"

        Http.BadStatus status ->
            "Bad status: " ++ String.fromInt status

        Http.BadBody body ->
            "Bad body: " ++ body
