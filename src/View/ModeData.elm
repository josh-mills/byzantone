module View.ModeData exposing (view)

import Byzantine.Accidental as Accidental
import Byzantine.ByzHtml.ModalSignature as ModalSignature
import Byzantine.Degree as Degree exposing (Degree)
import Byzantine.Mode as Mode exposing (Mode)
import Byzantine.Scale as Scale
import Html exposing (Html, button, div, h3, li, span, text, ul)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)
import Html.Extra
import List.Extra
import Model exposing (Modal(..))
import Model.DegreeDataDict as DegreeDataDict exposing (DegreeDataDict)
import Styles
import Update exposing (Msg(..))


view : Mode -> Html Msg
view mode =
    let
        modeData =
            Mode.data mode
    in
    div []
        [ h3 [ class "font-heading text-xl" ]
            [ text (Mode.toString mode) ]
        , div [ Styles.flexRowCentered, class "my-2 gap-4" ]
            (List.map ModalSignature.view modeData.signatures |> intersperseOr)
        , ul [ class "list-disc ps-4 my-2" ]
            [ listItem "Scale"
                (text (Scale.name modeData.scale))
            , listItem "Base"
                (Degree.text modeData.dominantTones.base)
            , listItem "Ison"
                (degreeList modeData.isonOptions)
            , listItem "Cadence Points"
                (ul [ class "list-disc ps-6" ]
                    [ listItemLevel2 "Final"
                        (Degree.text modeData.dominantTones.cadencePoints.final)
                    , nonEmptyLevel2Degrees "Complete"
                        modeData.dominantTones.cadencePoints.complete
                    , nonEmptyLevel2Degrees "Medial"
                        modeData.dominantTones.cadencePoints.medial
                    , nonEmptyLevel2Degrees "Incomplete"
                        modeData.dominantTones.cadencePoints.incomplete
                    ]
                )
            , listItem "Available Melodic Attractions"
                (ul [ class "list-disc ps-6" ]
                    (List.filterMap (attraction modeData.possibleInflections)
                        Degree.gamutList
                    )
                )
            ]
        , button
            [ Styles.buttonClass
            , class "my-2"
            , onClick (SelectModal (ModeModal Nothing))
            ]
            [ text "Back" ]
        ]


intersperseOr : List (Html msg) -> List (Html msg)
intersperseOr items =
    List.Extra.interweave items
        (List.repeat (List.length items - 1)
            (div [] [ text "~ or ~" ])
        )


{-| we'll probably need to think about styling here
-}
listItem : String -> Html msg -> Html msg
listItem label content =
    li []
        [ span [ class "font-heading text-lg" ] [ text label, text ": " ]
        , content
        ]


{-| we'll probably need to think about styling here
-}
listItemLevel2 : String -> Html msg -> Html msg
listItemLevel2 label content =
    li []
        [ span [ class "font-heading" ] [ text label, text ": " ]
        , content
        ]


nonEmptyLevel2Degrees : String -> List Degree -> Html msg
nonEmptyLevel2Degrees label degrees =
    Html.Extra.viewIf (not (List.isEmpty degrees))
        (listItemLevel2 label (degreeList degrees))


attraction : DegreeDataDict (Maybe Mode.Inflection) -> Degree -> Maybe (Html msg)
attraction inflections degree =
    DegreeDataDict.get degree inflections
        |> Maybe.map
            (\inflection ->
                li []
                    [ Degree.textOctave inflection.degree
                    , text ": "
                    , inflection.attractions
                        |> List.map (Accidental.Transient >> Accidental.toString >> text)
                        |> List.intersperse (text ", ")
                        |> span []
                    ]
            )


degreeList : List Degree -> Html msg
degreeList degrees =
    span []
        (List.map Degree.textOctave degrees
            |> List.intersperse (text ", ")
        )
