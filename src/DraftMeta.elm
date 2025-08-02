module DraftMeta exposing (DraftMeta, decoder)

import Draft exposing (Draft)
import Html as Decode
import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline as Decode


type alias DraftMeta =
    { setCode : String
    , format : String
    , timestamp : String
    , draftData : Draft
    }


decoder : Decoder DraftMeta
decoder =
    Decode.succeed DraftMeta
        |> Decode.required "set_code" Decode.string
        |> Decode.required "format" Decode.string
        |> Decode.required "timestamp" Decode.string
        |> Decode.required "draft_data" Draft.decodeDraft
