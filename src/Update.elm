module Update exposing (Msg(..), update)

import Array
import Browser.Dom as Dom
import Byzantine.Accidental as Accidental exposing (Accidental)
import Byzantine.Degree as Degree exposing (Degree(..))
import Byzantine.DetectedPitch as DetectedPitch
import Byzantine.Frequency exposing (Frequency, PitchStandard)
import Byzantine.Mode as Mode
import Byzantine.Pitch as Pitch exposing (Pitch)
import Byzantine.PitchPosition as PitchPosition
import Byzantine.Register exposing (Register)
import Http
import Maybe.Extra as Maybe
import ModeBuilder
import Model exposing (Modal, Model, Remote)
import Model.AudioSettings as AudioSettings exposing (AudioSettings, ListenRegister, Responsiveness(..))
import Model.ControlsMenu as ControlsMenu
import Model.DegreeDataDict as DegreeDataDict exposing (DegreeDataDict)
import Model.LayoutData exposing (LayoutData, LayoutSelection)
import Model.ModeSettings as ModeSettings exposing (ModeSettings)
import Model.PitchSpaceData as PitchSpaceData
import Model.PitchState as PitchState exposing (IsonStatus(..), PitchState, ProposedAccidental(..))
import Movement exposing (Movement)
import Process
import Remote.AboutCopy exposing (AboutCopy)
import Remote.Changelog exposing (Changelog)
import RemoteData
import Task
import Time


type Msg
    = ChangelogReceived (Result Http.Error Changelog)
    | CopyReceived (Result Http.Error AboutCopy)
    | CloseControlMenus
    | DomResult (Result Dom.Error ())
    | GotPitchSpaceElement (Result Dom.Error Dom.Element)
    | GotViewport Dom.Viewport
    | ViewportResize Int Int
    | Keydown String
    | ModeBuilderMsg ModeBuilder.Msg
    | NoOp
    | PitchButtonClicked Degree
    | SelectModal Modal
    | SelectPitch (Maybe Pitch) (Maybe Movement)
    | SelectProposedAccidental ProposedAccidental
    | SelectProposedMovement Movement
    | SetAudioMode AudioSettings.AudioMode
    | SetDetectedPitch { maybeFrequency : Maybe Frequency, timestamp : Time.Posix }
    | SetGain Float
    | SetIson IsonStatus
    | SetLayout LayoutSelection
    | SetPitchStandard PitchStandard
    | SetRangeStart String
    | SetRangeEnd String
    | SetPlaybackRegister Register
    | SetListenRegister ListenRegister
    | SetResponsiveness AudioSettings.Responsiveness
    | SetPitchFeedback AudioSettings.PitchFeedbackUnit
    | SetFilterIsonFromMic Bool
    | ToggleControlMenu ControlsMenu.MenuOption
    | ToggleHeaderCollapsed
    | ToggleMenu


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        NoOp ->
            ( model, getViewport )

        ChangelogReceived result ->
            ( updateRemote
                (\remote -> { remote | changelog = RemoteData.fromResult result })
                model
            , Cmd.none
            )

        CopyReceived result ->
            ( updateRemote
                (\remote -> { remote | aboutCopy = RemoteData.fromResult result })
                model
            , Cmd.none
            )

        CloseControlMenus ->
            ( { model | openControlMenus = ControlsMenu.init }
            , Cmd.none
            )

        DomResult _ ->
            -- just for dev purposes
            ( model, Cmd.none )

        GotPitchSpaceElement elementResult ->
            ( case elementResult of
                Ok element ->
                    updateLayoutData
                        (\layoutData -> { layoutData | pitchSpace = element })
                        model
                        |> resetPitchSpaceData

                Err _ ->
                    model
            , Cmd.none
            )

        GotViewport viewport ->
            ( updateLayoutData
                (\layoutData -> { layoutData | viewport = viewport })
                model
                |> resetPitchSpaceData
            , Task.attempt GotPitchSpaceElement (Dom.getElement "pitch-space")
            )

        ModeBuilderMsg subMsg ->
            let
                ( modeBuilderModel, modeBuilderCmd, maybeSelection ) =
                    ModeBuilder.update subMsg model.modeBuilder

                ajemApplications =
                    case maybeSelection of
                        Just (ModeBuilder.ByMode { mode }) ->
                            (Mode.data mode).ajemApplications

                        _ ->
                            []
            in
            ( { model | modeBuilder = modeBuilderModel }
                |> updateModeSettings
                    (\modeSettings ->
                        case maybeSelection of
                            Just _ ->
                                { modeSettings | selection = maybeSelection }

                            Nothing ->
                                modeSettings
                    )
                |> updatePitchState
                    (\pitchState ->
                        { pitchState
                            | appliedAccidentals =
                                List.foldl
                                    (\degree accidentals ->
                                        DegreeDataDict.set degree
                                            (Just (Accidental.Permanent Accidental.Ajem))
                                            accidentals
                                    )
                                    pitchState.appliedAccidentals
                                    ajemApplications
                        }
                    )
                |> clearInvalidIson
                |> resetPitchSpaceData
            , Cmd.map ModeBuilderMsg modeBuilderCmd
            )

        ViewportResize _ _ ->
            ( model
            , getViewport
            )

        PitchButtonClicked degree ->
            ( processPitchButtonClick model degree
            , Cmd.none
            )

        SelectModal modal ->
            handleModalSelection modal model

        SelectPitch maybePitch maybeMovement ->
            ( handleSelectPitch maybePitch maybeMovement model
            , Cmd.none
            )

        SelectProposedAccidental proposedAccidental ->
            ( updatePitchState
                (\pitchState -> { pitchState | proposedAccidental = proposedAccidental })
                model
                |> resetPitchSpaceData
            , Cmd.none
            )

        SelectProposedMovement movement ->
            ( handleSelectProposedMovement movement model
            , Cmd.none
            )

        SetAudioMode mode ->
            ( { model
                | detectedPitch = Nothing
                , pitchState = PitchState.resetKeepingIson model.pitchState
              }
                |> updateAudioSettings (\audioSettings -> { audioSettings | audioMode = mode })
                |> resetPitchSpaceData
            , getViewport
            )

        SetGain gain ->
            ( updateAudioSettings
                (\audioSettings -> { audioSettings | gain = clamp 0 1 gain })
                model
            , Cmd.none
            )

        SetIson ison ->
            ( handleSetIson ison model
            , Cmd.none
            )

        SetLayout layoutSelection ->
            ( updateLayoutData
                (\layoutData -> { layoutData | layoutSelection = layoutSelection })
                model
                |> resetPitchSpaceData
            , getViewport
            )

        SetPitchStandard pitchStandard ->
            ( updateAudioSettings
                (\audioSettings -> { audioSettings | pitchStandard = pitchStandard })
                model
            , Cmd.none
            )

        SetPlaybackRegister register ->
            ( updateAudioSettings
                (\audioSettings -> { audioSettings | playbackRegister = register })
                model
            , Cmd.none
            )

        SetListenRegister listenRegister ->
            ( updateAudioSettings
                (\audioSettings -> { audioSettings | listenRegister = listenRegister })
                model
            , Cmd.none
            )

        SetRangeStart start ->
            ( handleRangeUpdate RangeStart start model
            , Cmd.none
            )

        SetRangeEnd end ->
            ( handleRangeUpdate RangeEnd end model
            , Cmd.none
            )

        SetResponsiveness responsiveness ->
            ( updateAudioSettings
                (\audioSettings -> { audioSettings | responsiveness = responsiveness })
                model
            , Cmd.none
            )

        SetPitchFeedback pitchFeedback ->
            ( updateAudioSettings
                (\audioSettings -> { audioSettings | pitchFeedback = pitchFeedback })
                model
            , Cmd.none
            )

        SetFilterIsonFromMic filterIsonFromMic ->
            ( updateAudioSettings
                (\audioSettings -> { audioSettings | filterIsonFromMic = filterIsonFromMic })
                model
            , Cmd.none
            )

        SetDetectedPitch { maybeFrequency, timestamp } ->
            ( case model.audioSettings.audioMode of
                AudioSettings.Listen ->
                    updateDetectedPitch model maybeFrequency timestamp

                AudioSettings.Play ->
                    model
            , Cmd.none
            )

        ToggleControlMenu menuOption ->
            ( { model
                | openControlMenus =
                    ControlsMenu.toggle menuOption model.openControlMenus
              }
            , Cmd.none
            )

        ToggleHeaderCollapsed ->
            ( { model | headerIsOpen = not model.headerIsOpen }
            , Cmd.batch [ getViewportAfter 300, getViewportAfter 800 ]
            )

        ToggleMenu ->
            ( { model | menuOpen = not model.menuOpen }
            , if not model.menuOpen then
                focus "menu"

              else
                Cmd.none
            )

        Keydown key ->
            handleKeydown key model


{-| Steps the proposed accidental (flat/sharp) with the given function, e.g.,
`Accidental.raiseWithin`. The step is taken within the accidentals relevant to the
current selection (see `ModeSettings.relevantAccidentals`), mirroring the
accidental buttons that are enabled.
-}
handleAccidentalKey : (List Accidental -> Maybe Accidental -> Maybe Accidental) -> Model -> Model
handleAccidentalKey stepWithin model =
    let
        step =
            stepWithin (ModeSettings.relevantAccidentals model.modeSettings)
    in
    updatePitchState
        (\pitchState -> { pitchState | proposedAccidental = nextProposedAccidental step pitchState })
        model


{-| The next proposal after stepping. With no accidental proposed, this starts
from natural, and is left unchanged if there is nowhere to step. Stepping past the
last accidental proposes `CancelAccidental`, but only if there is an applied
accidental to cancel; otherwise the proposal is cleared.
-}
nextProposedAccidental : (Maybe Accidental -> Maybe Accidental) -> PitchState -> ProposedAccidental
nextProposedAccidental step pitchState =
    case pitchState.proposedAccidental of
        Apply accidental ->
            step (Just accidental)
                |> Maybe.map Apply
                |> Maybe.withDefault (cancelOrClear pitchState)

        _ ->
            step Nothing
                |> Maybe.map Apply
                |> Maybe.withDefault pitchState.proposedAccidental


cancelOrClear : PitchState -> ProposedAccidental
cancelOrClear pitchState =
    if PitchState.hasAppliedAccidentals pitchState then
        CancelAccidental

    else
        NoProposedAccidental


handleSelectPitch : Maybe Pitch -> Maybe Movement -> Model -> Model
handleSelectPitch maybePitch maybeMovement model =
    updatePitchState
        (\pitchState ->
            { pitchState
                | currentDegree = Maybe.map Pitch.unwrapDegree maybePitch
                , appliedAccidentals = updateAppliedAccidentals maybePitch pitchState
                , proposedAccidental = NoProposedAccidental
                , proposedMovement = determineProposedMovement maybePitch maybeMovement model
            }
        )
        model
        |> resetPitchSpaceData


{-| Updates accidental dictionary when pitch selection changes.
Clears old pitch accidental and sets new one if provided. A permanent accidental
persists, unless the new pitch carries an accidental of its own.
-}
updateAppliedAccidentals : Maybe Pitch -> PitchState -> DegreeDataDict (Maybe Accidental)
updateAppliedAccidentals maybePitch pitchState =
    case ( maybePitch, pitchState.currentDegree ) of
        ( Just newPitch, Just currentDegree ) ->
            pitchState.appliedAccidentals
                |> setPitchAccidental newPitch
                |> PitchState.clearTransientAccidental currentDegree

        ( Just newPitch, Nothing ) ->
            setPitchAccidental newPitch pitchState.appliedAccidentals

        ( Nothing, _ ) ->
            pitchState.appliedAccidentals


setPitchAccidental : Pitch -> DegreeDataDict (Maybe Accidental) -> DegreeDataDict (Maybe Accidental)
setPitchAccidental pitch appliedAccidentals =
    case Pitch.unwrapAccidental pitch of
        Just accidental ->
            DegreeDataDict.set (Pitch.unwrapDegree pitch) (Just accidental) appliedAccidentals

        Nothing ->
            PitchState.clearTransientAccidental (Pitch.unwrapDegree pitch) appliedAccidentals


determineProposedMovement : Maybe Pitch -> Maybe Movement -> Model -> Movement
determineProposedMovement maybePitch maybeMovement model =
    if Maybe.isJust maybePitch then
        Maybe.withDefault model.pitchState.proposedMovement maybeMovement

    else
        Movement.None


handleSelectProposedMovement : Movement -> Model -> Model
handleSelectProposedMovement movement model =
    let
        movementWithAccidental =
            computeMovementWithAccidental model movement

        validatedMovement =
            validateMovement model movementWithAccidental movement
    in
    updatePitchState
        (\pitchState -> { pitchState | proposedMovement = validatedMovement })
        model
        |> resetPitchSpaceData


computeMovementWithAccidental : Model -> Movement -> Movement
computeMovementWithAccidental model movement =
    Movement.applyAccidental
        (ModeSettings.pitchFrom model.modeSettings)
        (PitchState.unwrapProposedAccidental model.pitchState.proposedAccidental)
        movement


{-| Validates movement against scale rules. Returns movementWithAccidental if
valid, otherwise returns fallbackMovement.
-}
validateMovement : Model -> Movement -> Movement -> Movement
validateMovement model movementWithAccidental fallbackMovement =
    Maybe.unwrap Movement.None
        (\currentPitch ->
            if
                Movement.isValid (ModeSettings.scale model.modeSettings)
                    currentPitch
                    movementWithAccidental
            then
                movementWithAccidental

            else
                fallbackMovement
        )
        (PitchState.currentPitch model.modeSettings model.pitchState)


{-| If a mode is selected, clear the ison when it is not one of the mode's
`isonOptions`. An ison that is being changed (`SelectingIson`) keeps its
selecting status, but loses its current degree.
-}
clearInvalidIson : Model -> Model
clearInvalidIson model =
    case model.modeSettings.selection of
        Just (ModeBuilder.ByMode selected) ->
            let
                isValid degree =
                    List.member degree (Mode.data selected.mode).isonOptions
            in
            updatePitchState
                (\pitchState ->
                    case pitchState.ison of
                        Selected degree ->
                            if isValid degree then
                                pitchState

                            else
                                { pitchState | ison = NoIson }

                        SelectingIson (Just degree) ->
                            if isValid degree then
                                pitchState

                            else
                                { pitchState | ison = SelectingIson Nothing }

                        _ ->
                            pitchState
                )
                model

        _ ->
            model


type RangePointToUpdate
    = RangeStart
    | RangeEnd


{-| Updates range start/end by parsing string index into degree from gamut
array.
-}
handleRangeUpdate : RangePointToUpdate -> String -> Model -> Model
handleRangeUpdate rangePoint rangeValue model =
    updateModeSettings
        (\({ range } as modeSettings) ->
            String.toInt rangeValue
                |> Maybe.andThen (\i -> Array.get i Degree.gamut)
                |> Maybe.map
                    (\degree ->
                        case rangePoint of
                            RangeStart ->
                                { modeSettings | range = { range | start = degree } }

                            RangeEnd ->
                                { modeSettings | range = { range | end = degree } }
                    )
                |> Maybe.withDefault modeSettings
        )
        model
        |> resetPitchSpaceData


resetPitchSpaceData : Model -> Model
resetPitchSpaceData model =
    { model
        | pitchSpaceData =
            PitchSpaceData.init
                model.layoutData
                model.modeSettings
                model.pitchState
    }


updateDetectedPitch : Model -> Maybe Frequency -> Time.Posix -> Model
updateDetectedPitch model maybeFrequency timestamp =
    case maybeFrequency of
        Just frequency ->
            let
                audioSettings =
                    AudioSettings.setAutoListenRegister model.modeSettings model.audioSettings frequency
            in
            { model
                | audioSettings = audioSettings
                , detectedPitch =
                    Just
                        { detectedPitch = DetectedPitch.fromFrequency audioSettings model.pitchSpaceData frequency
                        , timestamp = timestamp
                        }
            }

        Nothing ->
            case model.detectedPitch of
                Just timestampedDetectedPitch ->
                    let
                        timeoutMillis =
                            case model.audioSettings.responsiveness of
                                Sensitive ->
                                    450

                                Smooth ->
                                    900

                        timeDiff =
                            Time.posixToMillis timestamp - Time.posixToMillis timestampedDetectedPitch.timestamp
                    in
                    if timeDiff > timeoutMillis then
                        { model | detectedPitch = Nothing }

                    else
                        model

                Nothing ->
                    model


updateRemote : (Remote -> Remote) -> Model -> Model
updateRemote f model =
    { model | remote = f model.remote }


updateAudioSettings : (AudioSettings -> AudioSettings) -> Model -> Model
updateAudioSettings f model =
    { model | audioSettings = f model.audioSettings }


updateLayoutData : (LayoutData -> LayoutData) -> Model -> Model
updateLayoutData f model =
    { model | layoutData = f model.layoutData }


updateModeSettings : (ModeSettings -> ModeSettings) -> Model -> Model
updateModeSettings f model =
    { model | modeSettings = f model.modeSettings }


setPitchState : PitchState -> Model -> Model
setPitchState pitchState model =
    { model | pitchState = pitchState }


updatePitchState : (PitchState -> PitchState) -> Model -> Model
updatePitchState f model =
    { model | pitchState = f model.pitchState }


{-| Clicking the pitch button has two different core behaviors, depending on the
audio mode.

If in Play mode, this is the main means of interacting with the playback engine:
it will select or deselect the pitch, apply or de-apply accidentals, or set the
ison.

If in Listen mode, this is used only for setting the ison (while selecting one)
or the accidental.

While an ison is being selected, only degrees that are eligible as an ison (see
`PitchSpaceData.isEligibleIson`) can be chosen. Clicking any other degree cancels
the selection, keeping the existing ison if there is one, and the click is then
handled as it would be outside of ison selection.

-}
processPitchButtonClick : Model -> Degree -> Model
processPitchButtonClick model degree =
    handlePitchButtonClick (cancelIneligibleIsonSelection model degree) degree


cancelIneligibleIsonSelection : Model -> Degree -> Model
cancelIneligibleIsonSelection model degree =
    case model.pitchState.ison of
        SelectingIson maybeCurrentIson ->
            if PitchSpaceData.isEligibleIson model.modeSettings model.pitchState degree then
                model

            else
                updatePitchState
                    (\pitchState ->
                        { pitchState
                            | ison =
                                Maybe.map Selected maybeCurrentIson
                                    |> Maybe.withDefault NoIson
                        }
                    )
                    model

        _ ->
            model


handlePitchButtonClick : Model -> Degree -> Model
handlePitchButtonClick model degree =
    case model.audioSettings.audioMode of
        AudioSettings.Listen ->
            case model.pitchState.ison of
                SelectingIson _ ->
                    updatePitchState
                        (\pitchState ->
                            { pitchState
                                | ison = Selected degree
                                , appliedAccidentals =
                                    PitchState.clearTransientAccidental degree
                                        pitchState.appliedAccidentals
                                , proposedAccidental = NoProposedAccidental
                            }
                        )
                        model
                        |> resetPitchSpaceData

                _ ->
                    updatePitchState
                        (\pitchState ->
                            { pitchState
                                | appliedAccidentals =
                                    applyAccidentalWithValidation model.modeSettings
                                        model.pitchState
                                        degree
                                , proposedAccidental = NoProposedAccidental
                            }
                        )
                        model
                        |> resetPitchSpaceData

        AudioSettings.Play ->
            let
                isCurrentDegree =
                    Just degree == model.pitchState.currentDegree

                -- depending on how this goes, we might want to pull this whole thing
                -- into the PitchState module.
                ( newIson, newCurrentDegree, newAppliedAccidentals ) =
                    case
                        ( model.pitchState.ison
                        , model.pitchState.proposedAccidental
                        , isCurrentDegree
                        )
                    of
                        ( SelectingIson _, _, _ ) ->
                            ( Selected degree
                            , model.pitchState.currentDegree
                            , PitchState.clearTransientAccidental degree
                                model.pitchState.appliedAccidentals
                            )

                        ( ison, CancelAccidental, _ ) ->
                            ( ison
                            , model.pitchState.currentDegree
                            , DegreeDataDict.set degree
                                Nothing
                                model.pitchState.appliedAccidentals
                            )

                        ( ison, Apply _, True ) ->
                            ( ison
                            , model.pitchState.currentDegree
                            , applyAccidentalWithValidation model.modeSettings
                                model.pitchState
                                degree
                            )

                        ( ison, NoProposedAccidental, True ) ->
                            ( ison
                            , Nothing
                            , PitchState.clearTransientAccidental degree
                                model.pitchState.appliedAccidentals
                            )

                        ( ison, Apply _, False ) ->
                            ( ison
                            , Just degree
                            , applyAccidentalWithValidation model.modeSettings
                                (leavingCurrentDegree model.pitchState)
                                degree
                            )

                        _ ->
                            ( model.pitchState.ison
                            , if model.pitchState.currentDegree == Just degree then
                                Nothing

                              else
                                Just degree
                            , clearCurrentDegreeAccidental
                                model.pitchState.currentDegree
                                model.pitchState.appliedAccidentals
                            )
            in
            updatePitchState
                (\pitchState ->
                    { pitchState
                        | currentDegree = newCurrentDegree
                        , ison = newIson
                        , appliedAccidentals = newAppliedAccidentals
                        , proposedAccidental = NoProposedAccidental
                    }
                )
                model
                |> resetPitchSpaceData


{-| Applies the proposed accidental to a degree, given the applied accidentals as
they are in the pitch state (see `applyProposedAccidentalToMovedDegree`).
-}
applyAccidentalWithValidation : ModeSettings -> PitchState -> Degree -> DegreeDataDict (Maybe Accidental)
applyAccidentalWithValidation modeSettings pitchState degree =
    case pitchState.proposedAccidental of
        Apply accidental ->
            if wouldInflectWithoutInversion modeSettings pitchState.appliedAccidentals accidental degree then
                DegreeDataDict.set degree (Just accidental) pitchState.appliedAccidentals

            else
                pitchState.appliedAccidentals

        CancelAccidental ->
            DegreeDataDict.set degree Nothing pitchState.appliedAccidentals

        NoProposedAccidental ->
            PitchState.clearTransientAccidental degree pitchState.appliedAccidentals


{-| The pitch state once the current degree has been left, so that its transient
accidental no longer affects the degree being moved to.
-}
leavingCurrentDegree : PitchState -> PitchState
leavingCurrentDegree pitchState =
    { pitchState
        | appliedAccidentals =
            clearCurrentDegreeAccidental pitchState.currentDegree pitchState.appliedAccidentals
    }


clearCurrentDegreeAccidental : Maybe Degree -> DegreeDataDict (Maybe Accidental) -> DegreeDataDict (Maybe Accidental)
clearCurrentDegreeAccidental currentDegree appliedAccidentals =
    case currentDegree of
        Just degree ->
            PitchState.clearTransientAccidental degree appliedAccidentals

        Nothing ->
            appliedAccidentals



-- KEYBOARD SHORTCUT HELPERS


handleKeydown : String -> Model -> ( Model, Cmd Msg )
handleKeydown key model =
    case key of
        "ArrowUp" ->
            moveAndFocus model 1

        "ArrowDown" ->
            moveAndFocus model -1

        "Escape" ->
            handleEscapeKey model

        "0" ->
            moveAndFocus model 0

        "1" ->
            moveAndFocus model 1

        "2" ->
            moveAndFocus model 2

        "3" ->
            moveAndFocus model 3

        "4" ->
            moveAndFocus model 4

        "5" ->
            moveAndFocus model 5

        "6" ->
            moveAndFocus model 6

        "7" ->
            moveAndFocus model 7

        "8" ->
            moveAndFocus model 8

        "9" ->
            moveAndFocus model 9

        "!" ->
            moveAndFocus model -1

        "@" ->
            moveAndFocus model -2

        "#" ->
            moveAndFocus model -3

        "$" ->
            moveAndFocus model -4

        "%" ->
            moveAndFocus model -5

        "^" ->
            moveAndFocus model -6

        "&" ->
            moveAndFocus model -7

        "*" ->
            moveAndFocus model -8

        "(" ->
            moveAndFocus model -9

        "n" ->
            setAndFocus model Ni

        "p" ->
            setAndFocus model Pa

        "b" ->
            setAndFocus model Bou

        "v" ->
            setAndFocus model Bou

        "g" ->
            setAndFocus model Ga

        "d" ->
            setAndFocus model Di

        "k" ->
            setAndFocus model Ke

        "z" ->
            setAndFocus model Zo_

        "i" ->
            handleIsonToggle model

        "f" ->
            ( handleAccidentalKey Accidental.lowerWithin model, Cmd.none )

        "s" ->
            ( handleAccidentalKey Accidental.raiseWithin model, Cmd.none )

        _ ->
            ( model, Cmd.none )


handleEscapeKey : Model -> ( Model, Cmd Msg )
handleEscapeKey model =
    if model.menuOpen then
        ( { model | menuOpen = False }
        , Task.attempt DomResult (Dom.blur "menu")
        )

    else
        ( model
            |> setPitchState PitchState.initialPitchState
            |> updatePitchState
                (\pitchState ->
                    { pitchState
                        | appliedAccidentals =
                            DegreeDataDict.fold
                                (\degree maybeAccidental acc ->
                                    if Maybe.unwrap False Accidental.isPermanent maybeAccidental then
                                        DegreeDataDict.set degree maybeAccidental acc

                                    else
                                        acc
                                )
                                pitchState.appliedAccidentals
                                model.pitchState.appliedAccidentals
                    }
                )
            |> resetPitchSpaceData
        , Cmd.none
        )


{-| Sets the ison status. Entering ison selection also closes any open control
menus.
-}
handleSetIson : IsonStatus -> Model -> Model
handleSetIson ison model =
    let
        updatedModel =
            updatePitchState
                (\pitchState -> { pitchState | ison = ison })
                model
                |> resetPitchSpaceData
    in
    case ison of
        PitchState.SelectingIson _ ->
            { updatedModel | openControlMenus = ControlsMenu.init }

        _ ->
            updatedModel


{-| The `i` shortcut steps through the same ison states as the ison button:
start selecting (from no ison, or to change a selected one), confirm the ison
being selected, or abandon a selection that has no ison.
-}
handleIsonToggle : Model -> ( Model, Cmd Msg )
handleIsonToggle model =
    case model.pitchState.ison of
        PitchState.NoIson ->
            ( handleSetIson (PitchState.SelectingIson Nothing) model
            , Task.attempt DomResult (Dom.focus "select-ison-button")
            )

        PitchState.SelectingIson (Just ison) ->
            ( handleSetIson (PitchState.Selected ison) model
            , Cmd.none
            )

        PitchState.SelectingIson Nothing ->
            ( handleSetIson PitchState.NoIson model
            , Task.attempt DomResult (Dom.focus "select-ison-button")
            )

        PitchState.Selected ison ->
            ( handleSetIson (PitchState.SelectingIson (Just ison)) model
            , Task.attempt DomResult (Dom.focus "select-ison-button")
            )


{-| Moves the current degree by the given interval. If an accidental is proposed,
it is applied to the destination degree, subject to the same validation as when
clicking a pitch button (see `applyProposedAccidentalToMovedDegree`). An interval
of zero stays on the current degree, so that the proposed accidental can be
applied to it.
-}
moveAndFocus : Model -> Int -> ( Model, Cmd Msg )
moveAndFocus model interval =
    let
        targetDegree =
            model.pitchState.currentDegree
                |> Maybe.andThen (\degree -> Degree.step degree interval)

        accidentalsWithoutCurrent =
            accidentalsBeforeMovingTo targetDegree model.pitchState

        appliedAccidentals =
            case targetDegree of
                Just degree ->
                    applyProposedAccidentalToMovedDegree model.modeSettings
                        accidentalsWithoutCurrent
                        model.pitchState.proposedAccidental
                        degree

                Nothing ->
                    accidentalsWithoutCurrent
    in
    ( updatePitchState
        (\pitchState ->
            { pitchState
                | currentDegree = targetDegree
                , proposedAccidental = NoProposedAccidental
                , appliedAccidentals = appliedAccidentals
            }
        )
        model
        |> resetPitchSpaceData
    , Maybe.unwrap Cmd.none
        (\degree ->
            Degree.toString degree
                |> (++) "p_"
                |> Dom.focus
                |> Task.attempt DomResult
        )
        targetDegree
    )


{-| The applied accidentals once the current degree has been left for the target
degree: the current degree's transient accidental is cleared (a permanent one
persists), unless the target is the current degree itself (e.g., a move of zero
steps), which keeps it.
-}
accidentalsBeforeMovingTo : Maybe Degree -> PitchState -> DegreeDataDict (Maybe Accidental)
accidentalsBeforeMovingTo targetDegree pitchState =
    if targetDegree == pitchState.currentDegree then
        pitchState.appliedAccidentals

    else
        clearCurrentDegreeAccidental pitchState.currentDegree pitchState.appliedAccidentals


{-| Applies the proposed accidental to a degree that the current pitch is moving
to (by `moveAndFocus` or `setAndFocus`), given the applied accidentals as they
will be once the previous degree's accidental is cleared.

  - `Apply` sets the accidental, but only if it is valid for the degree (see
    `ModeSettings.pitchFrom`) and does not invert the degree with its neighbor;
    otherwise the degree's accidentals are left as they were.
  - `CancelAccidental` clears the degree's accidental.
  - `NoProposedAccidental` leaves the degree's accidentals as they were.

-}
applyProposedAccidentalToMovedDegree :
    ModeSettings
    -> DegreeDataDict (Maybe Accidental)
    -> ProposedAccidental
    -> Degree
    -> DegreeDataDict (Maybe Accidental)
applyProposedAccidentalToMovedDegree modeSettings appliedAccidentals proposedAccidental degree =
    case proposedAccidental of
        Apply accidental ->
            if wouldInflectWithoutInversion modeSettings appliedAccidentals accidental degree then
                DegreeDataDict.set degree (Just accidental) appliedAccidentals

            else
                appliedAccidentals

        CancelAccidental ->
            DegreeDataDict.set degree Nothing appliedAccidentals

        NoProposedAccidental ->
            appliedAccidentals


{-| Whether the degree can take the accidental: it must be valid for the degree
in the current mode or scale, and the degree that the accidental affects (which is
not always the degree it is placed on; see `Accidental.effect`) must not cross
over the position of its adjacent degree in the direction of inflection.
Positions reflect the applied accidentals along with this one.
-}
wouldInflectWithoutInversion : ModeSettings -> DegreeDataDict (Maybe Accidental) -> Accidental -> Degree -> Bool
wouldInflectWithoutInversion modeSettings appliedAccidentals accidental degree =
    let
        withAccidental =
            DegreeDataDict.set degree (Just accidental) appliedAccidentals

        isValidHere =
            Pitch.unwrapAccidental (ModeSettings.pitchFrom modeSettings (Just accidental) degree)
                == Just accidental

        positions =
            ModeSettings.pitchPositions modeSettings
                (\degree_ -> DegreeDataDict.get degree_ withAccidental)
    in
    isValidHere
        && PitchPosition.staysShortOfNeighborsIn
            (\degree_ -> DegreeDataDict.get degree_ positions)
            accidental
            degree


{-| Selects the degree with a letter shortcut. While an ison is being selected,
this chooses the ison, but only if the degree is eligible (see
`PitchSpaceData.isEligibleIson`). As with clicking, an ineligible degree cancels
the selection, keeping the existing ison if there is one, and the key is then
handled as it would be outside of ison selection.
-}
setAndFocus : Model -> Degree -> ( Model, Cmd Msg )
setAndFocus model degree =
    let
        modelAfterCancel =
            cancelIneligibleIsonSelection model degree
    in
    ( case modelAfterCancel.pitchState.ison of
        PitchState.SelectingIson _ ->
            updatePitchState
                (\pitchState -> { pitchState | ison = PitchState.Selected degree })
                modelAfterCancel
                |> resetPitchSpaceData

        _ ->
            let
                accidentalsWithoutPrevious =
                    accidentalsBeforeMovingTo (Just degree) modelAfterCancel.pitchState
            in
            updatePitchState
                (\pitchState ->
                    { pitchState
                        | currentDegree = Just degree
                        , proposedAccidental = NoProposedAccidental
                        , appliedAccidentals =
                            applyProposedAccidentalToMovedDegree modelAfterCancel.modeSettings
                                accidentalsWithoutPrevious
                                pitchState.proposedAccidental
                                degree
                    }
                )
                modelAfterCancel
                |> resetPitchSpaceData
    , Degree.toString degree |> (++) "p_" |> Dom.focus |> Task.attempt DomResult
    )



-- CMD HELPERS


handleModalSelection : Modal -> Model -> ( Model, Cmd Msg )
handleModalSelection modal model =
    let
        focusCmd =
            if Model.modalOpen modal then
                focus "modal"

            else
                Cmd.none

        ( changelogCmd, maybeSetLoadingChangelog ) =
            case ( modal, model.remote.changelog ) of
                ( Model.ReleasesModal _, RemoteData.NotAsked ) ->
                    ( Remote.Changelog.fetch ChangelogReceived
                    , updateRemote (\remote -> { remote | changelog = RemoteData.Loading })
                    )

                _ ->
                    ( Cmd.none, identity )

        ( copyCmd, maybeSetLoadingCopy ) =
            case ( modal, model.remote.aboutCopy ) of
                ( Model.AboutModal, RemoteData.NotAsked ) ->
                    ( Remote.AboutCopy.fetch CopyReceived
                    , updateRemote (\remote -> { remote | aboutCopy = RemoteData.Loading })
                    )

                _ ->
                    ( Cmd.none, identity )
    in
    ( { model | modal = modal, menuOpen = False }
        |> maybeSetLoadingChangelog
        |> maybeSetLoadingCopy
    , Cmd.batch [ focusCmd, changelogCmd, copyCmd ]
    )


focus : String -> Cmd Msg
focus id =
    Task.attempt DomResult (Dom.focus id)


getViewport : Cmd Msg
getViewport =
    Task.perform GotViewport Dom.getViewport


getViewportAfter : Float -> Cmd Msg
getViewportAfter delay =
    Process.sleep delay
        |> Task.andThen (\_ -> Dom.getViewport)
        |> Task.perform GotViewport
