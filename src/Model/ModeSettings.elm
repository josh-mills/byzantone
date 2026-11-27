module Model.ModeSettings exposing (ModeSettings, initialModeSettings, isValidInflection, mode, pitch, pitchFrom, pitchPositions, pitches, range, relevantAccidentals, scale, signature)

{-| User-controlled settings for the mode. Minimalist at present, but this will
expand as the capability to select actual modes (beyond just a base scale) is
built out.
-}

import Byzantine.Accidental as Accidental exposing (Accidental)
import Byzantine.Degree exposing (Degree(..))
import Byzantine.Mode as Mode exposing (Mode, Range)
import Byzantine.Mode.Signature exposing (Signature)
import Byzantine.Pitch as Pitch exposing (Pitch)
import Byzantine.PitchPosition as PitchPosition exposing (PitchPosition)
import Byzantine.Scale exposing (Scale(..))
import ModeBuilder exposing (Selection(..))
import Model.DegreeDataDict as DegreeDataDict exposing (DegreeDataDict)


type alias ModeSettings =
    { range : Range
    , selection : Maybe Selection
    }


initialModeSettings : ModeSettings
initialModeSettings =
    { range = { start = Ni, end = Pa_ }
    , selection = Nothing
    }


{-| The range in effect. A selected mode supplies its own range; otherwise the
range stored in the settings is used.
-}
range : ModeSettings -> Range
range modeSettings =
    case mode modeSettings of
        Just selectedMode ->
            (Mode.data selectedMode).range

        Nothing ->
            modeSettings.range


{-| The scale in effect for the current selection. Defaults to `Diatonic` when
nothing has been selected.
-}
scale : ModeSettings -> Scale
scale modeSettings =
    case modeSettings.selection of
        Just (ByScale selectedScale) ->
            selectedScale

        Just (ByMode selected) ->
            (Mode.data selected.mode).scale

        Nothing ->
            SoftDiatonic


{-| The selected mode, if a defined mode (rather than only a scale) has been
selected.
-}
mode : ModeSettings -> Maybe Mode
mode modeSettings =
    case modeSettings.selection of
        Just (ByMode selected) ->
            Just selected.mode

        _ ->
            Nothing


{-| The signature the user selected, if a defined mode (rather than only a scale)
has been selected.
-}
signature : ModeSettings -> Maybe Signature
signature modeSettings =
    case modeSettings.selection of
        Just (ByMode selected) ->
            Just selected.signature

        _ ->
            Nothing


{-| The accidentals that are relevant to the current selection, sorted by moria
adjustment. A selected mode supplies its own (see `Mode.relevantAccidentals`);
otherwise every accidental is relevant.
-}
relevantAccidentals : ModeSettings -> List Accidental
relevantAccidentals modeSettings =
    case mode modeSettings of
        Just selectedMode ->
            Mode.relevantAccidentals selectedMode

        Nothing ->
            Accidental.all


{-| Can the accidental be applied to the degree? A selected mode decides (see
`Mode.isValidInflection`); otherwise the scale in effect does (see
`PitchPosition.isValidInflection`).
-}
isValidInflection : ModeSettings -> Accidental -> Degree -> Bool
isValidInflection modeSettings accidental degree =
    case mode modeSettings of
        Just selectedMode ->
            Mode.isValidInflection selectedMode accidental degree

        Nothing ->
            PitchPosition.isValidInflection (scale modeSettings) accidental degree


{-| Construct a pitch for a degree with an optional accidental. If a defined mode
is selected, the mode determines whether the accidental is valid for the degree
(see `Mode.pitchFrom`); otherwise the scale in effect does (see `Pitch.from`).
-}
pitchFrom : ModeSettings -> Maybe Accidental -> Degree -> Pitch
pitchFrom modeSettings =
    case mode modeSettings of
        Just selectedMode ->
            Mode.pitchFrom selectedMode

        Nothing ->
            Pitch.from (scale modeSettings)


{-| The pitch of a single degree, given the accidental (if any) placed on each
degree (see `pitches`).
-}
pitch : ModeSettings -> (Degree -> Maybe Accidental) -> Degree -> Pitch
pitch modeSettings accidentalAt degree =
    let
        effectiveAccidentalAt placedOn =
            pitchFrom modeSettings (accidentalAt placedOn) placedOn
                |> Pitch.unwrapAccidental
    in
    pitchFrom modeSettings (accidentalAt degree) degree
        |> Pitch.affectedBy (PitchPosition.shiftFromOthers effectiveAccidentalAt degree)


{-| The pitch of every degree, given the accidental (if any) placed on each
degree. An accidental has no effect where it isn't valid for the degree (see
`pitchFrom`). Accidentals placed on other degrees are taken into account: for
example, the ajem placed on Γα makes the pitch of Βου an affected pitch (see
`Pitch.affectedBy`).
-}
pitches : ModeSettings -> (Degree -> Maybe Accidental) -> DegreeDataDict Pitch
pitches modeSettings accidentalAt =
    let
        ownPitches =
            DegreeDataDict.init
                (\degree -> pitchFrom modeSettings (accidentalAt degree) degree)

        effectiveAccidentalAt degree =
            DegreeDataDict.get degree ownPitches |> Pitch.unwrapAccidental
    in
    DegreeDataDict.init
        (\degree ->
            DegreeDataDict.get degree ownPitches
                |> Pitch.affectedBy (PitchPosition.shiftFromOthers effectiveAccidentalAt degree)
        )


{-| The pitch position of every degree, given the accidental (if any) placed on
each degree. This is the position of each of the `pitches`.
-}
pitchPositions : ModeSettings -> (Degree -> Maybe Accidental) -> DegreeDataDict PitchPosition
pitchPositions modeSettings accidentalAt =
    let
        allPitches =
            pitches modeSettings accidentalAt
    in
    DegreeDataDict.init
        (\degree ->
            Pitch.position (scale modeSettings) (DegreeDataDict.get degree allPitches)
        )
