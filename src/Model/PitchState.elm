module Model.PitchState exposing
    ( PitchState, initialPitchState, resetKeepingIson, clearTransientAccidental
    , IsonStatus(..), ison
    , ProposedAccidental(..), unwrapProposedAccidental
    , currentPitch, appliedPitches, appliedPositions, hasAppliedAccidentals
    )

{-| User-controlled pitch state.

@docs PitchState, initialPitchState, resetKeepingIson, clearTransientAccidental

@docs IsonStatus, ison

@docs ProposedAccidental, unwrapProposedAccidental

@docs currentPitch, appliedPitches, appliedPositions, hasAppliedAccidentals

-}

import Byzantine.Accidental exposing (Accidental(..))
import Byzantine.Degree as Degree exposing (Degree)
import Byzantine.Pitch as Pitch exposing (Pitch)
import Byzantine.PitchPosition exposing (PitchPosition)
import Model.DegreeDataDict as DegreeDataDict exposing (DegreeDataDict)
import Model.ModeSettings as ModeSettings exposing (ModeSettings)
import Movement exposing (Movement)


type alias PitchState =
    { currentDegree : Maybe Degree
    , ison : IsonStatus
    , proposedAccidental : ProposedAccidental
    , appliedAccidentals : DegreeDataDict (Maybe Accidental)
    , proposedMovement : Movement
    }


initialPitchState : PitchState
initialPitchState =
    { currentDegree = Nothing
    , ison = NoIson
    , proposedAccidental = NoProposedAccidental
    , appliedAccidentals = DegreeDataDict.init (always Nothing)
    , proposedMovement = Movement.None
    }


{-| Reset to the initial pitch state, but keep the current ison sounding. Used
when changing audio modes, since the ison is independent of the mode. Permanent
accidentals are kept as well, since they last until explicitly cancelled.

An ison selection in progress is settled: if there is a current ison it is
kept as `Selected`, otherwise there is no ison.

-}
resetKeepingIson : PitchState -> PitchState
resetKeepingIson pitchState =
    { initialPitchState
        | appliedAccidentals =
            DegreeDataDict.init
                (\degree ->
                    case DegreeDataDict.get degree pitchState.appliedAccidentals of
                        Just (Permanent ajem) ->
                            Just (Permanent ajem)

                        _ ->
                            Nothing
                )
        , ison =
            case pitchState.ison of
                NoIson ->
                    NoIson

                SelectingIson maybeDegree ->
                    Maybe.map Selected maybeDegree
                        |> Maybe.withDefault NoIson

                Selected degree ->
                    Selected degree
    }


{-| Clear the accidental on a degree, unless it is permanent. Transient
accidentals last for a single iteration of the pitch, but a permanent accidental
persists until it is explicitly cancelled (with `CancelAccidental`).
-}
clearTransientAccidental : Degree -> DegreeDataDict (Maybe Accidental) -> DegreeDataDict (Maybe Accidental)
clearTransientAccidental degree appliedAccidentals =
    case DegreeDataDict.get degree appliedAccidentals of
        Just (Permanent _) ->
            appliedAccidentals

        _ ->
            DegreeDataDict.set degree Nothing appliedAccidentals


{-| A `Selecting` variant for `IsonStatus` is used to indicate when a user is in
the process of changing the current ison. The `Maybe Degree` payload represents
the current ison, which enables continuous pitch when changing the ison.
-}
type IsonStatus
    = NoIson
    | SelectingIson (Maybe Degree)
    | Selected Degree


{-| Current pitch of the ison status.
-}
ison : IsonStatus -> Maybe Pitch
ison isonStatus =
    case isonStatus of
        NoIson ->
            Nothing

        SelectingIson maybeDegree ->
            Maybe.map Pitch.natural maybeDegree

        Selected degree ->
            Just (Pitch.natural degree)


{-| Is an accidental applied to any degree? If not, there is nothing for
`CancelAccidental` to cancel.
-}
hasAppliedAccidentals : PitchState -> Bool
hasAppliedAccidentals pitchState =
    Degree.gamutList
        |> List.any
            (\degree ->
                DegreeDataDict.get degree pitchState.appliedAccidentals /= Nothing
            )


{-| Evaluate the current pitch as a function of the current degree with
reference to the applied accidentals, including those placed on other degrees
that affect it.
-}
currentPitch : ModeSettings -> PitchState -> Maybe Pitch
currentPitch modeSettings pitchState =
    Maybe.map
        (ModeSettings.pitch modeSettings (appliedAccidentalAt pitchState))
        pitchState.currentDegree


{-| The pitch of every degree, reflecting the applied accidentals, including
those that are placed on one degree and affect another. This leaves out the
proposed accidental and movement.
-}
appliedPitches : ModeSettings -> PitchState -> DegreeDataDict Pitch
appliedPitches modeSettings pitchState =
    ModeSettings.pitches modeSettings (appliedAccidentalAt pitchState)


appliedAccidentalAt : PitchState -> Degree -> Maybe Accidental
appliedAccidentalAt pitchState degree =
    DegreeDataDict.get degree pitchState.appliedAccidentals


{-| The pitch position of every degree, reflecting the applied accidentals. This
is the position of each of the `appliedPitches`.
-}
appliedPositions : ModeSettings -> PitchState -> DegreeDataDict PitchPosition
appliedPositions modeSettings pitchState =
    ModeSettings.pitchPositions modeSettings (appliedAccidentalAt pitchState)


type ProposedAccidental
    = Apply Accidental
    | CancelAccidental
    | NoProposedAccidental


unwrapProposedAccidental : ProposedAccidental -> Maybe Accidental
unwrapProposedAccidental proposedAccidental =
    case proposedAccidental of
        Apply accidental ->
            Just accidental

        CancelAccidental ->
            Nothing

        NoProposedAccidental ->
            Nothing
