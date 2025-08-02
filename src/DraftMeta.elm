module DraftMeta exposing (DraftMeta, decoder, parseDraftIDFromPublicURL)

import Draft exposing (Draft)
import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline as Decode
import Url
import Url.Parser as UrlP exposing ((</>))


type alias DraftMeta =
    { setCode : String
    , draftData : Draft
    }


decoder : Decoder DraftMeta
decoder =
    Decode.succeed DraftMeta
        |> Decode.required "expansion" (Decode.string |> Decode.map (\s -> String.toLower s))
        |> Decode.required "picks" Draft.decodeDraft


{-| Parse the draft ID from the public URL.

e.g. the public URL for draft ID `490bda1edc574d71a2768a7d7a415a25` is
<https://www.17lands.com/draft/490bda1edc574d71a2768a7d7a415a25>

-}
parseDraftIDFromPublicURL : String -> Result String String
parseDraftIDFromPublicURL url =
    let
        draftURLP =
            UrlP.s "draft" </> UrlP.string
    in
    String.trim url
        |> Url.fromString
        |> (\maybeUrl ->
                case maybeUrl of
                    Just u ->
                        case UrlP.parse draftURLP u of
                            Just draftID ->
                                Result.Ok draftID

                            Nothing ->
                                Result.Err "parsing failed"

                    Nothing ->
                        Result.Err "not a valid URL"
           )
