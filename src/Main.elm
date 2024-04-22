module Main exposing (..)

import Browser exposing (Document)
import Card exposing (CardData)
import Database
import Draft exposing (Draft)
import Html exposing (Html, button, div, img, span, text)
import Html.Attributes exposing (alt, attribute, class, classList, disabled, src)
import Html.Events as Events exposing (onClick)
import Html.Keyed as Keyed
import Json.Decode exposing (decodeString)
import Round
import Zipper


main =
    Browser.document
        { init = init
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }


type Model
    = Ready ReadyModel
    | Error ErrorModel


type alias ReadyModel =
    { draft : Draft
    , database : Database.Database
    , highlighted : Maybe Draft.PickCard
    , flipHighlighted : Bool
    }


type alias ErrorModel =
    { error : String
    }


init : { setData : String, draftData : String } -> ( Model, Cmd Msg )
init flags =
    case ( Draft.decode flags.draftData, Database.decode flags.setData flags.draftData ) of
        ( Ok draftData, Ok database ) ->
            ( Ready
                { draft = draftData
                , database = database
                , highlighted = Nothing
                , flipHighlighted = False
                }
            , Cmd.none
            )

        ( Err err, Ok _ ) ->
            ( Error { error = "Error decoding draft data: " ++ err }, Cmd.none )

        ( Ok _, Err err ) ->
            ( Error { error = "Error decoding set data: " ++ err }, Cmd.none )

        ( Err draftError, Err databaseError ) ->
            ( Error { error = "Error decoding draft data: " ++ draftError ++ ", set data: " ++ databaseError }, Cmd.none )


type Msg
    = Increment
    | Decrement
    | Highlight Draft.PickCard
    | FlipHighlightedCard


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case model of
        Ready mdl ->
            case msg of
                Increment ->
                    ( Ready { mdl | draft = Zipper.moveRight mdl.draft }, Cmd.none )

                Decrement ->
                    ( Ready { mdl | draft = Zipper.moveLeft mdl.draft }, Cmd.none )

                Highlight card ->
                    ( Ready
                        { mdl
                            | highlighted = Just card
                            , flipHighlighted = False
                        }
                    , Cmd.none
                    )

                FlipHighlightedCard ->
                    ( Ready { mdl | flipHighlighted = not mdl.flipHighlighted }, Cmd.none )

        Error mdl ->
            ( Error mdl, Cmd.none )


view : Model -> Document Msg
view model =
    { title = "Drafter"
    , body =
        [ case model of
            Ready mdl ->
                viewReady mdl

            Error mdl ->
                viewError mdl
        ]
    }


viewReady : ReadyModel -> Html Msg
viewReady model =
    div [ class "grid grid-cols-12 gap-6 h-full bg-slate-100" ]
        [ viewSidebar model
        , viewDraft model.draft
        , viewHighlightedCard model
        ]


viewSidebar : ReadyModel -> Html Msg
viewSidebar model =
    div [ class "col-span-2 p-6 bg-slate-600" ]
        [ button
            [ onClick Decrement
            , disabled (not (Zipper.hasLeft model.draft))
            ]
            [ text "Previous" ]
        , span [] [ text ("Pick " ++ String.fromInt (Zipper.position model.draft)) ]
        , button
            [ onClick Increment
            , disabled (not (Zipper.hasRight model.draft))
            ]
            [ text "Next" ]
        ]


viewError : ErrorModel -> Html Msg
viewError model =
    div [ class "error" ]
        [ text model.error ]


viewDraft : Draft -> Html Msg
viewDraft draft =
    let
        chosen =
            (Zipper.focus draft).chosen

        picks =
            List.map (\c -> viewKeyedCard (chosen.name == c.name) c)
                (Zipper.focus draft).available
    in
    -- Making this a keyed node forces Elm to recreate each card when the card name changes,
    -- so the old image doesn't hang around during loading of the new card image
    Keyed.node "div"
        [ class "col-span-8 grid grid-cols-8 auto-rows-min gap-6 p-6" ]
        picks


viewHighlightedCard : ReadyModel -> Html Msg
viewHighlightedCard model =
    div [ class "col-span-2 shadow-xl bg-slate-600 p-6" ]
        [ case model.highlighted of
            Just highlighted ->
                let
                    url =
                        case ( model.flipHighlighted, highlighted.backImage ) of
                            ( True, Just backUrl ) ->
                                backUrl

                            _ ->
                                highlighted.frontImage
                in
                div
                    []
                    [ img
                        [ src url
                        , alt highlighted.name
                        , onClick FlipHighlightedCard
                        ]
                        []
                    , viewCardDetailedPerformance model.database highlighted
                    ]

            Nothing ->
                div [] []
        ]


formatPercentage : Float -> String
formatPercentage value =
    Round.round 2 (value * 100) ++ "%"


viewCardDetailedPerformance : Database.Database -> Draft.PickCard -> Html Msg
viewCardDetailedPerformance db { name } =
    let
        makeCardFacts : CardData -> List ( String, String )
        makeCardFacts cardData =
            [ ( "Pick rate"
              , Just <|
                    formatPercentage (Card.pickRate cardData)
              )
            , ( "GIHWR"
              , Maybe.map formatPercentage cardData.performance.gameInHandWinRate
              )
            , ( "ALPA"
              , Maybe.map (Round.round 2) cardData.performance.averagePickPosition
              )
            , ( "ALSA"
              , Maybe.map (Round.round 2) cardData.performance.averageSeenPosition
              )
            ]
                |> List.filterMap (\( label, value ) -> Maybe.map (\v -> ( label, v )) value)

        viewFact : ( String, String ) -> Html Msg
        viewFact ( label, value ) =
            div
                [ class "" ]
                [ div [] [ text label ]
                , div [] [ text value ]
                ]
    in
    case Database.get name db of
        Just cardData ->
            div
                [ class "" ]
                (List.map viewFact (makeCardFacts cardData))

        Nothing ->
            div [] [ text "Could not find card in database" ]


viewKeyedCard : Bool -> Draft.PickCard -> ( String, Html Msg )
viewKeyedCard wasChosen { name, frontImage, backImage } =
    ( name
    , div
        [ classList
            [ ( "border-4 border-green-500", wasChosen )
            ]
        , Events.onMouseEnter (Highlight { name = name, frontImage = frontImage, backImage = backImage })
        ]
        [ img [ src frontImage, alt name ] [] ]
    )
