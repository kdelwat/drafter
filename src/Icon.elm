module Icon exposing (..)

import Html exposing (Html)
import Svg exposing (path, svg)
import Svg.Attributes exposing (d, stroke, strokeWidth, viewBox)


chevronUp : Html msg
chevronUp =
    svg [ viewBox "0 0 24 24", stroke "currentColor", strokeWidth "1.5" ]
        [ path [ d "m4.5 15.75 7.5-7.5 7.5 7.5" ] []
        ]


chevronDown : Html msg
chevronDown =
    svg [ viewBox "0 0 24 24", stroke "currentColor", strokeWidth "1.5" ]
        [ path [ d "m19.5 8.25-7.5 7.5-7.5-7.5" ] []
        ]
