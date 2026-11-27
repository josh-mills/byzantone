module Tests exposing (..)

import Array
import Byzantine.Accidental as Accidental exposing (Accidental(..), Ajem(..), Attraction(..))
import Byzantine.Degree as Degree exposing (Degree(..))
import Byzantine.Interval as Interval
import Byzantine.Martyria as Martyria
import Byzantine.Mode as Mode exposing (Mode(..))
import Byzantine.Mode.Signature as Signature
import Byzantine.Pitch as Pitch
import Byzantine.PitchPosition as PitchPosition
import Byzantine.Scale as Scale exposing (Scale(..))
import Expect
import List.Extra
import Maybe.Extra as Maybe
import Model
import Model.AudioSettings as AudioSettings
import Model.DegreeDataDict as DegreeDataDict
import Model.PitchSpaceData as PitchSpaceData
import Model.PitchState as PitchState exposing (IsonStatus(..), ProposedAccidental(..))
import Movement
import Test exposing (Test, describe, test)
import Update exposing (Msg(..))


degreeTests : Test
degreeTests =
    describe "Test Degree logic"
        [ describe "indexOf is correct"
            (Degree.gamut
                |> Array.toList
                |> List.indexedMap
                    (\i degree ->
                        test ("getting " ++ String.fromInt i) <|
                            \_ ->
                                Expect.equal (Just degree)
                                    (Array.get (Degree.indexOf degree) Degree.gamut)
                    )
            )
        , describe "gamut is exhaustive" <|
            [ test "length is correct" <|
                \_ ->
                    Expect.equal
                        (List.length gamutBuilder)
                        (Array.length Degree.gamut)
            , test "contents match" <|
                \_ ->
                    Expect.equal
                        (Array.toList Degree.gamut)
                        gamutBuilder
            ]
        , describe "all pitches have a pitch position" <|
            List.concatMap
                (\scale ->
                    List.map
                        (\degree ->
                            test (Scale.name scale ++ " pitch position for " ++ Degree.toString degree ++ " is not negative") <|
                                \_ ->
                                    PitchPosition.pitchPosition scale degree Nothing
                                        |> PitchPosition.unwrap
                                        |> Expect.greaterThan -1
                        )
                        gamutBuilder
                )
                Scale.all
        ]


gamutBuilder : List Degree
gamutBuilder =
    let
        next : List Degree -> List Degree
        next degrees =
            case List.head degrees of
                Nothing ->
                    GA :: degrees |> next

                Just GA ->
                    DI :: degrees |> next

                Just DI ->
                    KE :: degrees |> next

                Just KE ->
                    Zo :: degrees |> next

                Just Zo ->
                    Ni :: degrees |> next

                Just Ni ->
                    Pa :: degrees |> next

                Just Pa ->
                    Bou :: degrees |> next

                Just Bou ->
                    Ga :: degrees |> next

                Just Ga ->
                    Di :: degrees |> next

                Just Di ->
                    Ke :: degrees |> next

                Just Ke ->
                    Zo_ :: degrees |> next

                Just Zo_ ->
                    Ni_ :: degrees |> next

                Just Ni_ ->
                    Pa_ :: degrees |> next

                Just Pa_ ->
                    Bou_ :: degrees |> next

                Just Bou_ ->
                    Ga_ :: degrees |> next

                Just Ga_ ->
                    degrees
    in
    next [] |> List.reverse


accidentalTests : Test
accidentalTests =
    describe "Accidental Tests"
        [ test "Accidental.all is complete and unique" <|
            \_ ->
                Expect.equalLists accidentalBuilder Accidental.all
        , test "allFlats ++ allSharps equals all" <|
            \_ ->
                Expect.equalLists (Accidental.allFlats ++ Accidental.allSharps) Accidental.all
        , describe "accidentals in the Accidental.all function are in ascending order" <|
            (Accidental.all
                |> List.map Accidental.moriaAdjustment
                |> List.Extra.uniquePairs
                |> List.map
                    (\( a, b ) ->
                        test (String.fromInt a ++ " is less than " ++ String.fromInt b) <|
                            \_ -> Expect.lessThan b a
                    )
            )
        , test "the ajem adjusts by -4 moria" <|
            \_ ->
                Accidental.moriaAdjustment (Permanent Ajem)
                    |> Expect.equal -4
        , test "the ajem directly applies -4 moria on Ζω" <|
            \_ ->
                [ Zo, Zo_ ]
                    |> List.map (Accidental.effect (Permanent Ajem))
                    |> Expect.equalLists (List.repeat 2 (Accidental.DirectApplication -4))
        , test "the ajem raises the degree below by 2 moria on Γα" <|
            \_ ->
                [ Ga, Ga_ ]
                    |> List.map (Accidental.effect (Permanent Ajem))
                    |> Expect.equalLists
                        (List.repeat 2 (Accidental.IndirectApplication { steps = -1, moria = 2 }))
        , test "a transient accidental is applied directly wherever it is placed" <|
            \_ ->
                Degree.gamutList
                    |> List.concatMap
                        (\degree ->
                            Accidental.all
                                |> List.filter
                                    (\accidental ->
                                        Accidental.effect accidental degree
                                            /= Accidental.DirectApplication (Accidental.moriaAdjustment accidental)
                                    )
                        )
                    |> Expect.equalLists []
        , test "toString and fromString round-trip for every accidental, including the ajem" <|
            \_ ->
                (Permanent Ajem :: Accidental.all)
                    |> List.filter (\accidental -> Accidental.fromString (Accidental.toString accidental) /= Ok accidental)
                    |> Expect.equalLists []
        ]


accidentalBuilder : List Accidental
accidentalBuilder =
    let
        next : List Accidental -> List Accidental
        next accidentals =
            case List.head accidentals of
                Nothing ->
                    Transient Flat8 :: accidentals |> next

                Just (Transient Flat8) ->
                    Transient Flat6 :: accidentals |> next

                Just (Transient Flat6) ->
                    Transient Flat4 :: accidentals |> next

                Just (Transient Flat4) ->
                    Transient Flat2 :: accidentals |> next

                Just (Transient Flat2) ->
                    Transient Sharp2 :: accidentals |> next

                Just (Transient Sharp2) ->
                    Transient Sharp4 :: accidentals |> next

                Just (Transient Sharp4) ->
                    Transient Sharp6 :: accidentals |> next

                Just (Transient Sharp6) ->
                    Transient Sharp8 :: accidentals |> next

                Just (Transient Sharp8) ->
                    accidentals

                Just (Permanent Ajem) ->
                    accidentals
    in
    next [] |> List.reverse


accidentalSteppingTests : Test
accidentalSteppingTests =
    let
        stepCase name step candidates from expected =
            test name <|
                \_ -> Expect.equal expected (step candidates from)
    in
    describe "Accidental stepping"
        [ describe "over every accidental, steps one at a time without crossing natural"
            [ stepCase "raise from natural" Accidental.raiseWithin Accidental.all Nothing (Just (Transient Sharp2))
            , stepCase "raise Sharp2" Accidental.raiseWithin Accidental.all (Just (Transient Sharp2)) (Just (Transient Sharp4))
            , stepCase "raise Sharp6" Accidental.raiseWithin Accidental.all (Just (Transient Sharp6)) (Just (Transient Sharp8))
            , stepCase "raise Sharp8" Accidental.raiseWithin Accidental.all (Just (Transient Sharp8)) Nothing
            , stepCase "raise Flat8" Accidental.raiseWithin Accidental.all (Just (Transient Flat8)) (Just (Transient Flat6))
            , stepCase "raise Flat4" Accidental.raiseWithin Accidental.all (Just (Transient Flat4)) (Just (Transient Flat2))
            , stepCase "raise Flat2 does not cross to a sharp" Accidental.raiseWithin Accidental.all (Just (Transient Flat2)) Nothing
            , stepCase "lower from natural" Accidental.lowerWithin Accidental.all Nothing (Just (Transient Flat2))
            , stepCase "lower Flat2" Accidental.lowerWithin Accidental.all (Just (Transient Flat2)) (Just (Transient Flat4))
            , stepCase "lower Flat6" Accidental.lowerWithin Accidental.all (Just (Transient Flat6)) (Just (Transient Flat8))
            , stepCase "lower Flat8" Accidental.lowerWithin Accidental.all (Just (Transient Flat8)) Nothing
            , stepCase "lower Sharp8" Accidental.lowerWithin Accidental.all (Just (Transient Sharp8)) (Just (Transient Sharp6))
            , stepCase "lower Sharp4" Accidental.lowerWithin Accidental.all (Just (Transient Sharp4)) (Just (Transient Sharp2))
            , stepCase "lower Sharp2 does not cross to a flat" Accidental.lowerWithin Accidental.all (Just (Transient Sharp2)) Nothing
            ]
        , describe "within a subset of candidates"
            [ stepCase "raise from natural skips irrelevant accidentals" Accidental.raiseWithin [ Transient Sharp4, Transient Sharp8 ] Nothing (Just (Transient Sharp4))
            , stepCase "raise skips over an irrelevant accidental" Accidental.raiseWithin [ Transient Sharp4, Transient Sharp8 ] (Just (Transient Sharp4)) (Just (Transient Sharp8))
            , stepCase "raise from an accidental that is not itself a candidate" Accidental.raiseWithin [ Transient Sharp4, Transient Sharp8 ] (Just (Transient Sharp6)) (Just (Transient Sharp8))
            , stepCase "raise from natural ignores flat candidates" Accidental.raiseWithin [ Transient Flat2, Transient Flat4 ] Nothing Nothing
            , stepCase "raise from a flat ignores sharp candidates" Accidental.raiseWithin [ Transient Sharp4 ] (Just (Transient Flat2)) Nothing
            , stepCase "raise picks the nearest candidate regardless of order" Accidental.raiseWithin [ Transient Sharp6, Transient Sharp2 ] Nothing (Just (Transient Sharp2))
            , stepCase "lower from natural skips irrelevant accidentals" Accidental.lowerWithin [ Transient Flat4, Transient Flat8 ] Nothing (Just (Transient Flat4))
            , stepCase "lower skips over an irrelevant accidental" Accidental.lowerWithin [ Transient Flat4, Transient Flat8 ] (Just (Transient Flat4)) (Just (Transient Flat8))
            , stepCase "lower from natural ignores sharp candidates" Accidental.lowerWithin [ Transient Sharp2 ] Nothing Nothing
            , stepCase "lower picks the nearest candidate regardless of order" Accidental.lowerWithin [ Transient Flat6, Transient Flat2 ] Nothing (Just (Transient Flat2))
            , stepCase "no candidates" Accidental.raiseWithin [] Nothing Nothing
            ]
        ]


pitchStateTests : Test
pitchStateTests =
    describe "PitchState Tests"
        [ test "hasAppliedAccidentals is False initially" <|
            \_ ->
                PitchState.hasAppliedAccidentals PitchState.initialPitchState
                    |> Expect.equal False
        , test "hasAppliedAccidentals is True when any degree has an accidental" <|
            \_ ->
                let
                    pitchState =
                        PitchState.initialPitchState
                in
                { pitchState
                    | appliedAccidentals =
                        DegreeDataDict.set Zo_ (Just (Transient Sharp2)) pitchState.appliedAccidentals
                }
                    |> PitchState.hasAppliedAccidentals
                    |> Expect.equal True
        ]


modeTests : Test
modeTests =
    describe "Mode Tests"
        [ test "Mode.all is complete and unique" <|
            \_ ->
                Expect.equalLists modeBuilder Mode.all
        , test "every Signature belongs to at least one Mode" <|
            \_ ->
                let
                    modeSignatures =
                        List.concatMap (Mode.data >> .signatures) Mode.all
                in
                Signature.all
                    |> List.filter (\signature -> not (List.member signature modeSignatures))
                    |> Expect.equalLists []
        , test "relevantAccidentals collects each possible accidental once, sorted by moria adjustment" <|
            \_ ->
                Mode.relevantAccidentals AuthenticOne_Ke_Papadic
                    |> Expect.equalLists [ Transient Flat4, Transient Flat2, Transient Sharp2, Transient Sharp4, Transient Sharp6 ]
        , test "relevantAccidentals is unique and covers every possible inflection for every Mode" <|
            \_ ->
                Mode.all
                    |> List.filter
                        (\mode ->
                            let
                                relevant =
                                    Mode.relevantAccidentals mode
                            in
                            relevant
                                /= List.Extra.unique relevant
                                || List.any
                                    (\degree ->
                                        DegreeDataDict.get degree (Mode.data mode).possibleInflections
                                            |> Maybe.map (.attractions >> List.all (\attraction -> List.member (Transient attraction) relevant) >> not)
                                            |> Maybe.withDefault False
                                    )
                                    Degree.gamutList
                        )
                    |> Expect.equalLists []
        ]


{-| Walks through every `Mode` constructor in declaration order. Because the
`case` expression must be exhaustive, adding a constructor to `Mode` without
updating this builder is a compile error, which in turn forces `Mode.all` to be
kept in sync via the test above.
-}
modeBuilder : List Mode
modeBuilder =
    let
        next : List Mode -> List Mode
        next modes =
            case List.head modes of
                Nothing ->
                    AuthenticOne_Ke_Papadic :: modes |> next

                Just AuthenticOne_Ke_Papadic ->
                    AuthenticOne_Pa_Eirmologic :: modes |> next

                Just AuthenticOne_Pa_Eirmologic ->
                    AuthenticOne_Pa_Sticheraric :: modes |> next

                Just AuthenticOne_Pa_Sticheraric ->
                    AuthenticOne_Pa_Papadic :: modes |> next

                Just AuthenticOne_Pa_Papadic ->
                    AuthenticTwo_Di :: modes |> next

                Just AuthenticTwo_Di ->
                    AuthenticThree_Ga_Eirmologic :: modes |> next

                Just AuthenticThree_Ga_Eirmologic ->
                    AuthenticThree_Ga_Papadic :: modes |> next

                Just AuthenticThree_Ga_Papadic ->
                    AuthenticFour_Bou_Legetos :: modes |> next

                Just AuthenticFour_Bou_Legetos ->
                    AuthenticFour_Di_Agia :: modes |> next

                Just AuthenticFour_Di_Agia ->
                    AuthenticFour_Pa_Sticheraric :: modes |> next

                Just AuthenticFour_Pa_Sticheraric ->
                    AuthenticFour_DiBou :: modes |> next

                Just AuthenticFour_DiBou ->
                    PlagalOne_Pa_Sticheraric :: modes |> next

                Just PlagalOne_Pa_Sticheraric ->
                    PlagalOne_Pa_Papadic :: modes |> next

                Just PlagalOne_Pa_Papadic ->
                    PlagalOne_Ke_Eirmologic :: modes |> next

                Just PlagalOne_Ke_Eirmologic ->
                    PlagalOne_Pa_Pentaphone :: modes |> next

                Just PlagalOne_Pa_Pentaphone ->
                    PlagalOne_Pa_Phrygian :: modes |> next

                Just PlagalOne_Pa_Phrygian ->
                    PlagalOne_Pa_Minor :: modes |> next

                Just PlagalOne_Pa_Minor ->
                    PlagalTwo_Pa :: modes |> next

                Just PlagalTwo_Pa ->
                    PlagalTwo_Di :: modes |> next

                Just PlagalTwo_Di ->
                    PlagalTwo_Di_Triphone :: modes |> next

                Just PlagalTwo_Di_Triphone ->
                    PlagalThree_Ga :: modes |> next

                Just PlagalThree_Ga ->
                    PlagalThree_Zo :: modes |> next

                Just PlagalThree_Zo ->
                    PlagalThree_Zo_Hard :: modes |> next

                Just PlagalThree_Zo_Hard ->
                    PlagalFour_Ni :: modes |> next

                Just PlagalFour_Ni ->
                    PlagalFour_Ga :: modes |> next

                Just PlagalFour_Ga ->
                    modes
    in
    next [] |> List.reverse


degreeDataDictTests : Test
degreeDataDictTests =
    describe "DegreeDataDict Tests"
        [ describe "init with identity maps degrees to themselves" <|
            let
                dict =
                    DegreeDataDict.init identity
            in
            List.map
                (\degree ->
                    test (Degree.toString degree ++ " maps to itself") <|
                        \_ ->
                            Expect.equal degree (DegreeDataDict.get degree dict)
                )
                Degree.gamutList
        , test "init creates dict with correct values" <|
            \_ ->
                let
                    dict =
                        DegreeDataDict.init (Degree.indexOf >> String.fromInt)
                in
                Expect.equal "5" (DegreeDataDict.get Pa dict)
        , test "set updates correct degree" <|
            \_ ->
                let
                    dict =
                        DegreeDataDict.init (always 0)
                            |> DegreeDataDict.set Di 42
                in
                Expect.all
                    [ \d -> Expect.equal 42 (DegreeDataDict.get Di d)
                    , \d -> Expect.equal 0 (DegreeDataDict.get Pa d)
                    ]
                    dict
        , test "get returns correct values for all degrees" <|
            \_ ->
                let
                    dict =
                        DegreeDataDict.init Degree.toString
                in
                Expect.all
                    [ \d -> Expect.equal "GA" (DegreeDataDict.get GA d)
                    , \d -> Expect.equal "Zo" (DegreeDataDict.get Zo d)
                    , \d -> Expect.equal "Pa" (DegreeDataDict.get Pa d)
                    , \d -> Expect.equal "Ga_" (DegreeDataDict.get Ga_ d)
                    ]
                    dict
        ]


pitchStateResetTests : Test
pitchStateResetTests =
    let
        resetIson ison =
            { initialPitchState | ison = ison }
                |> PitchState.resetKeepingIson
                |> .ison

        initialPitchState =
            PitchState.initialPitchState
    in
    describe "PitchState.resetKeepingIson"
        [ test "keeps no ison" <|
            \_ -> Expect.equal NoIson (resetIson NoIson)
        , test "keeps a selected ison" <|
            \_ -> Expect.equal (Selected Di) (resetIson (Selected Di))
        , test "settles an in-progress selection that has a current ison" <|
            \_ -> Expect.equal (Selected Di) (resetIson (SelectingIson (Just Di)))
        , test "drops an in-progress selection with no current ison" <|
            \_ -> Expect.equal NoIson (resetIson (SelectingIson Nothing))
        , test "resets everything else" <|
            \_ ->
                { initialPitchState
                    | ison = Selected Di
                    , currentDegree = Just Ke
                }
                    |> PitchState.resetKeepingIson
                    |> Expect.equal { initialPitchState | ison = Selected Di }
        ]


{-| The pitch space is small enough to cover exhaustively: every scale, every
degree, every accidental, and every combination of applied accidentals (or none)
on the neighboring degrees. Each case is checked against an oracle written in
plain integer moria taken straight from the position tables, so it shares no
logic with `PitchPosition.staysShortOfNeighbor`.
-}
pitchPositionInflectionTests : Test
pitchPositionInflectionTests =
    describe "PitchPosition inflection, exhaustively"
        [ describe "staysShortOfNeighbor agrees with the oracle"
            (perScaleAndDegree "oracle" staysShortOracleFailures)
        , describe "staysShortOfNeighbor is monotonic in the size of the accidental"
            (perScaleAndDegree "monotonic" monotonicFailures)
        , describe "isValidInflection agrees with the oracle"
            (perScaleAndDegree "isValidInflection" isValidInflectionOracleFailures)
        , describe "isValidInflection never inflects outward from the edge of the gamut"
            (perScaleAndDegree "edges" outwardEdgeFailures)
        ]


{-| One degree of one scale, with an accidental to try and the applied
accidentals (if any) on the degrees below and above.
-}
type alias InflectionCase =
    { scale : Scale
    , index : Int
    , degree : Degree
    , accidental : Accidental
    , belowState : Maybe Accidental
    , aboveState : Maybe Accidental
    }


accidentalStates : List (Maybe Accidental)
accidentalStates =
    Nothing :: List.map Just Accidental.all


neighborStates : List ( Maybe Accidental, Maybe Accidental )
neighborStates =
    List.concatMap (\below -> List.map (Tuple.pair below) accidentalStates) accidentalStates


inflectionCase : Scale -> ( Int, Degree ) -> ( Maybe Accidental, Maybe Accidental ) -> Accidental -> InflectionCase
inflectionCase scale ( index, degree ) ( belowState, aboveState ) accidental =
    { scale = scale
    , index = index
    , degree = degree
    , accidental = accidental
    , belowState = belowState
    , aboveState = aboveState
    }


allInflectionCases : Scale -> ( Int, Degree ) -> List InflectionCase
allInflectionCases scale scaleDegree =
    List.concatMap
        (\states -> List.map (inflectionCase scale scaleDegree states) Accidental.all)
        neighborStates


stateToString : Maybe Accidental -> String
stateToString =
    Maybe.unwrap "natural" Accidental.toString


describeCase : InflectionCase -> String
describeCase c =
    String.join " "
        [ Scale.name c.scale
        , Degree.toString c.degree
        , Accidental.toString c.accidental
        , "below:"
        , stateToString c.belowState
        , "above:"
        , stateToString c.aboveState
        ]


{-| One test per scale and degree, failing with every offending case.
-}
perScaleAndDegree : String -> (Scale -> ( Int, Degree ) -> List String) -> List Test
perScaleAndDegree label failuresFor =
    Scale.all
        |> List.concatMap
            (\scale ->
                Degree.gamutList
                    |> List.indexedMap Tuple.pair
                    |> List.map
                        (\( index, degree ) ->
                            test (label ++ ": " ++ Scale.name scale ++ " " ++ Degree.toString degree) <|
                                \_ -> Expect.equal [] (failuresFor scale ( index, degree ))
                        )
            )


{-| The function under test, with neighbors reflecting the case's applied
accidentals.
-}
actualStaysShort : InflectionCase -> Bool
actualStaysShort c =
    let
        positionAt index state =
            PitchPosition.pitchPositions c.scale
                |> Array.get index
                |> Maybe.map
                    (\position ->
                        Maybe.unwrap position
                            (\accidental -> PitchPosition.shift (Accidental.moriaAdjustment accidental) position)
                            state
                    )
    in
    PitchPosition.staysShortOfNeighbor (Accidental.moriaAdjustment c.accidental)
        { below = positionAt (c.index - 1) c.belowState
        , above = positionAt (c.index + 1) c.aboveState
        }
        (PitchPosition.pitchPosition c.scale c.degree (Just c.accidental))


{-| The oracle: is the inflected position short of the neighbor in the direction
of inflection? Written against raw integer moria from the position table.
-}
oracleStaysShort : InflectionCase -> Bool
oracleStaysShort c =
    let
        moriaAt index state =
            PitchPosition.pitchPositions c.scale
                |> Array.get index
                |> Maybe.map
                    (\position ->
                        PitchPosition.unwrap position
                            + Maybe.unwrap 0 Accidental.moriaAdjustment state
                    )

        inflected =
            Maybe.withDefault -1 (moriaAt c.index (Just c.accidental))
    in
    if Accidental.moriaAdjustment c.accidental > 0 then
        Maybe.unwrap False (\above -> above > inflected) (moriaAt (c.index + 1) c.aboveState)

    else
        Maybe.unwrap False (\below -> below < inflected) (moriaAt (c.index - 1) c.belowState)


staysShortOracleFailures : Scale -> ( Int, Degree ) -> List String
staysShortOracleFailures scale scaleDegree =
    allInflectionCases scale scaleDegree
        |> List.filter (\c -> actualStaysShort c /= oracleStaysShort c)
        |> List.map describeCase


allowedRank : Bool -> Int
allowedRank allowed =
    if allowed then
        0

    else
        1


{-| If a sharp is allowed, every smaller sharp is too; likewise flats.
-}
monotonicFailures : Scale -> ( Int, Degree ) -> List String
monotonicFailures scale scaleDegree =
    let
        allowedFirst results =
            results == List.sortBy allowedRank results

        isMonotonic states =
            let
                allowed =
                    inflectionCase scale scaleDegree states >> actualStaysShort
            in
            allowedFirst (List.map allowed Accidental.allSharps)
                && allowedFirst (List.map allowed (List.reverse Accidental.allFlats))
    in
    neighborStates
        |> List.filter (not << isMonotonic)
        |> List.map
            (\( below, above ) ->
                Scale.name scale
                    ++ " "
                    ++ Degree.toString (Tuple.second scaleDegree)
                    ++ " below: "
                    ++ stateToString below
                    ++ " above: "
                    ++ stateToString above
            )


{-| `isValidInflection` is the natural-neighbor case.
-}
isValidInflectionOracleFailures : Scale -> ( Int, Degree ) -> List String
isValidInflectionOracleFailures scale (( _, degree ) as scaleDegree) =
    Accidental.all
        |> List.map (inflectionCase scale scaleDegree ( Nothing, Nothing ))
        |> List.filter
            (\c -> PitchPosition.isValidInflection scale c.accidental degree /= oracleStaysShort c)
        |> List.map describeCase


{-| The edges of the gamut have nothing to inflect toward.
-}
outwardEdgeFailures : Scale -> ( Int, Degree ) -> List String
outwardEdgeFailures scale ( index, degree ) =
    let
        outward =
            if index == List.length Degree.gamutList - 1 then
                Accidental.allSharps

            else if index == 0 then
                Accidental.allFlats

            else
                []
    in
    outward
        |> List.filter (\accidental -> PitchPosition.isValidInflection scale accidental degree)
        |> List.map (\accidental -> Scale.name scale ++ " " ++ Degree.toString degree ++ " " ++ Accidental.toString accidental)


permanentAccidentalPersistenceTests : Test
permanentAccidentalPersistenceTests =
    let
        initialModel =
            Model.init
                { userAgent = "", isMobileDevice = False, hasTouchScreen = False }
                { width = 1000, height = 800 }
                Nothing
                False

        send msg model =
            Update.update msg model |> Tuple.first

        applyTo accidental degree =
            send (SelectProposedAccidental (Apply accidental))
                >> send (PitchButtonClicked degree)

        appliedAt degree model =
            DegreeDataDict.get degree model.pitchState.appliedAccidentals

        ajem =
            Permanent Ajem

        withAjem =
            applyTo ajem Zo_ initialModel

        withSharp =
            applyTo (Transient Sharp2) Pa initialModel
    in
    describe "permanent accidental persistence"
        [ test "the ajem is applied" <|
            \_ ->
                appliedAt Zo_ withAjem
                    |> Expect.equal (Just ajem)
        , test "a transient accidental is cleared when moving to another degree" <|
            \_ ->
                send (PitchButtonClicked Bou) withSharp
                    |> appliedAt Pa
                    |> Expect.equal Nothing
        , test "a permanent accidental persists when moving to another degree" <|
            \_ ->
                send (PitchButtonClicked Bou) withAjem
                    |> appliedAt Zo_
                    |> Expect.equal (Just ajem)
        , test "a permanent accidental persists when its degree is deselected" <|
            \_ ->
                send (PitchButtonClicked Zo_) withAjem
                    |> appliedAt Zo_
                    |> Expect.equal (Just ajem)
        , test "a permanent accidental persists when the audio mode changes" <|
            \_ ->
                send (SetAudioMode AudioSettings.Listen) withAjem
                    |> appliedAt Zo_
                    |> Expect.equal (Just ajem)
        , test "a permanent accidental is removed by an explicit cancel" <|
            \_ ->
                withAjem
                    |> send (PitchButtonClicked Bou)
                    |> send (SelectProposedAccidental CancelAccidental)
                    |> send (PitchButtonClicked Zo_)
                    |> appliedAt Zo_
                    |> Expect.equal Nothing
        ]


ajemMartyriaTests : Test
ajemMartyriaTests =
    let
        signatureOf scale pitch =
            Martyria.for scale pitch |> Martyria.unwrap |> Tuple.second

        ajemOn degree =
            Pitch.inflected SoftDiatonic (Permanent Ajem) degree
    in
    describe "martyria with the ajem"
        [ test "the ajem on Zo_ gives the NaNa signature" <|
            \_ ->
                ajemOn Zo_
                    |> Result.map (signatureOf SoftDiatonic)
                    |> Expect.equal (Ok Martyria.NaNa)
        , test "the ajem on Zo gives the NaNa signature" <|
            \_ ->
                ajemOn Zo
                    |> Result.map (signatureOf SoftDiatonic)
                    |> Expect.equal (Ok Martyria.NaNa)
        , test "the ajem keeps the degree" <|
            \_ ->
                ajemOn Zo_
                    |> Result.map (\pitch -> Martyria.for SoftDiatonic pitch |> Martyria.unwrap |> Tuple.first)
                    |> Expect.equal (Ok Zo_)
        , test "natural Zo_ keeps its usual signature" <|
            \_ ->
                signatureOf SoftDiatonic (Pitch.natural Zo_)
                    |> Expect.equal Martyria.Legetos
        , test "a transient accidental does not change the signature" <|
            \_ ->
                Pitch.inflected SoftDiatonic (Transient Flat4) Zo_
                    |> Result.map (signatureOf SoftDiatonic)
                    |> Expect.equal (Ok Martyria.Legetos)
        ]


ajemInflectionTests : Test
ajemInflectionTests =
    let
        ajem =
            Permanent Ajem

        validPlaces scale =
            Degree.gamutList
                |> List.filter (\degree -> PitchPosition.isValidInflection scale ajem degree)
    in
    describe "ajem inflection"
        [ test "is valid only on Zo, Ga, Zo_, and Ga_ in the soft diatonic scale" <|
            \_ ->
                validPlaces SoftDiatonic
                    |> Expect.equalLists [ Zo, Ga, Zo_, Ga_ ]
        , test "is not valid in any other scale" <|
            \_ ->
                [ HardDiatonic, SoftChromatic, HardChromatic ]
                    |> List.concatMap validPlaces
                    |> Expect.equalLists []
        , test "is valid for a mode only on Zo, Ga, Zo_, and Ga_, when the mode uses the soft diatonic scale" <|
            \_ ->
                Mode.all
                    |> List.filter
                        (\mode ->
                            let
                                places =
                                    Degree.gamutList
                                        |> List.filter (Mode.isValidInflection mode ajem)
                            in
                            if (Mode.data mode).scale == SoftDiatonic then
                                places /= [ Zo, Ga, Zo_, Ga_ ]

                            else
                                not (List.isEmpty places)
                        )
                    |> Expect.equalLists []
        ]


{-| The ajem on Γα doesn't alter Γα, but raises Βου so that it is 6 moria beneath Γα.
-}
ajemOnGaPositionTests : Test
ajemOnGaPositionTests =
    let
        ajem =
            Permanent Ajem

        naturalPosition degree =
            PitchPosition.pitchPosition SoftDiatonic degree Nothing
                |> PitchPosition.unwrap

        positionWith accidentals degree =
            PitchPosition.pitchPositionIn SoftDiatonic
                (\placedOn -> List.Extra.find (Tuple.first >> (==) placedOn) accidentals |> Maybe.map Tuple.second)
                degree
                |> PitchPosition.unwrap

        withAjemOn placedOn =
            positionWith [ ( placedOn, ajem ) ]

        movedBy placedOn =
            Degree.gamutList
                |> List.filter (\degree -> withAjemOn placedOn degree /= naturalPosition degree)
    in
    describe "the ajem on Γα"
        [ test "raises Bou to 6 moria beneath Ga" <|
            \_ ->
                ( withAjemOn Ga Bou, withAjemOn Ga Ga )
                    |> Expect.equal ( 66, 72 )
        , test "raises Bou_ to 6 moria beneath Ga_" <|
            \_ ->
                ( withAjemOn Ga_ Bou_, withAjemOn Ga_ Ga_ )
                    |> Expect.equal ( 138, 144 )
        , test "affects only the degree below" <|
            \_ ->
                ( movedBy Ga, movedBy Ga_ )
                    |> Expect.equal ( [ Bou ], [ Bou_ ] )
        , test "does not alter Γα itself when considered in isolation" <|
            \_ ->
                PitchPosition.pitchPosition SoftDiatonic Ga (Just ajem)
                    |> PitchPosition.unwrap
                    |> Expect.equal (naturalPosition Ga)
        , test "stacks with an accidental on the degree below" <|
            \_ ->
                positionWith [ ( Ga, ajem ), ( Bou, Transient Sharp4 ) ] Bou
                    |> Expect.equal 70
        , test "the ajem on Zo still lowers Zo by 4 moria, and nothing else" <|
            \_ ->
                ( withAjemOn Zo Zo, movedBy Zo )
                    |> Expect.equal ( 30, [ Zo ] )
        , test "a sharp that would reach Γα once Bou has been raised is an inversion" <|
            \_ ->
                let
                    staysShort sharp =
                        PitchPosition.staysShortOfNeighborsIn
                            (\degree ->
                                PitchPosition.pitchPositionIn SoftDiatonic
                                    (\placedOn ->
                                        if placedOn == Ga then
                                            Just ajem

                                        else if placedOn == Bou then
                                            Just (Transient sharp)

                                        else
                                            Nothing
                                    )
                                    degree
                            )
                            (Transient sharp)
                            Bou
                in
                ( staysShort Sharp4, staysShort Sharp6 )
                    |> Expect.equal ( True, False )
        ]


ajemOnGaPitchSpaceTests : Test
ajemOnGaPitchSpaceTests =
    let
        initialModel =
            Model.init
                { userAgent = "", isMobileDevice = False, hasTouchScreen = False }
                { width = 1000, height = 800 }
                Nothing
                False

        send msg model =
            Update.update msg model |> Tuple.first

        applyTo accidental degree =
            send (SelectProposedAccidental (Apply accidental))
                >> send (PitchButtonClicked degree)

        appliedAt degree model =
            DegreeDataDict.get degree model.pitchState.appliedAccidentals

        positionAt degree model =
            DegreeDataDict.get degree model.pitchSpaceData.pitchPositions
                |> PitchPosition.unwrap

        intervalSizeBetween from to model =
            PitchSpaceData.intervalsWithVisibility SoftDiatonic model.pitchSpaceData
                |> List.filter
                    (\( interval, _ ) ->
                        Pitch.unwrapDegree interval.from == from && Pitch.unwrapDegree interval.to == to
                    )
                |> List.map (Tuple.first >> Interval.unwrapSize)

        ajem =
            Permanent Ajem

        withAjemOnGa =
            applyTo ajem Ga initialModel
    in
    describe "the ajem on Γα in the pitch space"
        [ test "is applied" <|
            \_ ->
                appliedAt Ga withAjemOnGa
                    |> Expect.equal (Just ajem)
        , test "raises the position of Bou, leaving Pa and Ga" <|
            \_ ->
                ( positionAt Pa withAjemOnGa, positionAt Bou withAjemOnGa, positionAt Ga withAjemOnGa )
                    |> Expect.equal ( 54, 66, 72 )
        , test "makes the pitch of Bou affected, without an accidental of its own" <|
            \_ ->
                DegreeDataDict.get Bou withAjemOnGa.pitchSpaceData.pitches
                    |> Expect.equal (Pitch.affectedBy 2 (Pitch.natural Bou))
        , test "does not affect the pitch of Ga" <|
            \_ ->
                DegreeDataDict.get Ga withAjemOnGa.pitchSpaceData.pitches
                    |> Expect.equal (Pitch.from SoftDiatonic (Just ajem) Ga)
        , test "is the current pitch's own position when Bou is selected" <|
            \_ ->
                withAjemOnGa
                    |> send (PitchButtonClicked Bou)
                    |> (\model -> PitchState.currentPitch model.modeSettings model.pitchState)
                    |> Maybe.map (Pitch.position SoftDiatonic >> PitchPosition.unwrap)
                    |> Expect.equal (Just 66)
        , test "is reflected in the sizes of the intervals around Bou" <|
            \_ ->
                ( intervalSizeBetween Pa Bou withAjemOnGa, intervalSizeBetween Bou Ga withAjemOnGa )
                    |> Expect.equal ( [ 12 ], [ 6 ] )
        , test "sizes every interval as the difference between the pitch positions" <|
            \_ ->
                PitchSpaceData.intervalsWithVisibility SoftDiatonic withAjemOnGa.pitchSpaceData
                    |> List.filter
                        (\( interval, _ ) ->
                            Interval.unwrapSize interval
                                /= (positionAt (Pitch.unwrapDegree interval.to) withAjemOnGa
                                        - positionAt (Pitch.unwrapDegree interval.from) withAjemOnGa
                                   )
                        )
                    |> List.length
                    |> Expect.equal 0
        , test "is reflected in the position of Bou for playback" <|
            \_ ->
                PitchState.appliedPositions withAjemOnGa.modeSettings withAjemOnGa.pitchState
                    |> DegreeDataDict.get Bou
                    |> PitchPosition.unwrap
                    |> Expect.equal 66
        , test "is removed by an explicit cancel, restoring Bou" <|
            \_ ->
                withAjemOnGa
                    |> send (SelectProposedAccidental CancelAccidental)
                    |> send (PitchButtonClicked Ga)
                    |> positionAt Bou
                    |> Expect.equal 64
        , test "is reflected in the visible range when Bou_ ends the range" <|
            \_ ->
                initialModel
                    |> send (SetRangeEnd (String.fromInt (Degree.indexOf Bou_)))
                    |> applyTo ajem Ga_
                    |> send (PitchButtonClicked Pa)
                    |> (\model -> PitchPosition.unwrap model.pitchSpaceData.visibleRange.endPosition)
                    |> Expect.equal 138
        , test "is not blocked by a transient accidental on the degree being left" <|
            \_ ->
                initialModel
                    |> applyTo (Transient Sharp6) Bou
                    |> applyTo ajem Ga
                    |> appliedAt Ga
                    |> Expect.equal (Just ajem)
        , test "allows a sharp on Bou that stays short of Ga" <|
            \_ ->
                withAjemOnGa
                    |> applyTo (Transient Sharp4) Bou
                    |> appliedAt Bou
                    |> Expect.equal (Just (Transient Sharp4))
        , test "does not allow a sharp on Bou that would reach Ga" <|
            \_ ->
                withAjemOnGa
                    |> applyTo (Transient Sharp6) Bou
                    |> appliedAt Bou
                    |> Expect.equal Nothing
        , describe "when proposed for a movement to Γα"
            [ test "previews Bou, in the positions and in the intervals, but does not apply it" <|
                \_ ->
                    let
                        proposed =
                            initialModel
                                |> send (PitchButtonClicked Pa)
                                |> send (SelectProposedAccidental (Apply ajem))
                                |> send (SelectProposedMovement (Movement.AscendTo (Pitch.natural Ga)))
                    in
                    ( positionAt Bou proposed
                    , intervalSizeBetween Bou Ga proposed
                    , DegreeDataDict.get Bou proposed.pitchSpaceData.pitches
                    )
                        |> Expect.equal ( 66, [ 6 ], Pitch.natural Bou )
            ]
        ]


{-| Pitches affected by an accidental on another degree carry the shift, so
intervals can still be determined from the pitches alone.
-}
affectedPitchTests : Test
affectedPitchTests =
    let
        bouAffected =
            Pitch.affectedBy 2 (Pitch.natural Bou)

        gaWithAjem =
            Pitch.from SoftDiatonic (Just (Permanent Ajem)) Ga

        position pitch =
            Pitch.position SoftDiatonic pitch |> PitchPosition.unwrap

        interval =
            Interval.create SoftDiatonic bouAffected gaWithAjem
    in
    describe "pitches affected by an accidental on another degree"
        [ test "are positioned with the shift" <|
            \_ ->
                ( position (Pitch.natural Bou), position bouAffected )
                    |> Expect.equal ( 64, 66 )
        , test "keep the degree and have no accidental of their own" <|
            \_ ->
                ( Pitch.unwrapDegree bouAffected, Pitch.unwrapAccidental bouAffected, Pitch.isInflected bouAffected )
                    |> Expect.equal ( Bou, Nothing, False )
        , test "keep an accidental of their own, and add its effect to the shift" <|
            \_ ->
                Pitch.inflected SoftDiatonic (Transient Sharp4) Bou
                    |> Result.map (Pitch.affectedBy 2)
                    |> Result.map (\pitch -> ( Pitch.unwrapAccidental pitch, position pitch ))
                    |> Expect.equal (Ok ( Just (Transient Sharp4), 70 ))
        , test "shifts accumulate, and cancelling them out leaves the original pitch" <|
            \_ ->
                ( position (Pitch.affectedBy 2 bouAffected)
                , Pitch.affectedBy -2 bouAffected == Pitch.natural Bou
                )
                    |> Expect.equal ( 68, True )
        , test "encode and decode round-trip, with and without an accidental of their own" <|
            \_ ->
                [ bouAffected
                , Pitch.affectedBy -2 (Pitch.natural Zo_)
                , Pitch.inflected SoftDiatonic (Transient Sharp4) Bou |> Result.map (Pitch.affectedBy 2) |> Result.withDefault bouAffected
                ]
                    |> List.filter
                        (\pitch ->
                            (Pitch.encode SoftDiatonic pitch |> Pitch.decode) /= Ok ( SoftDiatonic, pitch )
                        )
                    |> Expect.equalLists []
        , test "decode fails for a malformed shift" <|
            \_ ->
                Pitch.decode "ds|a|Bou|two|none"
                    |> Result.toMaybe
                    |> Expect.equal Nothing
        , test "decode fails for an accidental that isn't valid for the degree" <|
            \_ ->
                Pitch.decode "ds|a|Pa|2|ajem"
                    |> Result.toMaybe
                    |> Expect.equal Nothing
        , test "an interval from an affected pitch is sized by the pitches alone" <|
            \_ ->
                Interval.unwrapSize interval
                    |> Expect.equal 6
        , test "the interval encodes and decodes, verifying its size" <|
            \_ ->
                Interval.encode SoftDiatonic interval
                    |> Interval.decode
                    |> Expect.equal (Ok interval)
        , test "the interval does not decode if its size disagrees with the pitches" <|
            \_ ->
                Interval.encode SoftDiatonic interval
                    |> String.replace "~6~" "~8~"
                    |> Interval.decode
                    |> Result.toMaybe
                    |> Expect.equal Nothing
        ]


pitchPositionTests : Test
pitchPositionTests =
    let
        base =
            PitchPosition.pitchPosition SoftDiatonic Di Nothing

        shifted moria =
            PitchPosition.shift moria base

        neighbors =
            { below = Just (shifted -8), above = Just (shifted 8) }
    in
    describe "PitchPosition.staysShortOfNeighbor"
        [ test "a sharp short of the neighbor above is allowed" <|
            \_ ->
                PitchPosition.staysShortOfNeighbor 6 neighbors (shifted 6)
                    |> Expect.equal True
        , test "a sharp reaching the neighbor above is not allowed" <|
            \_ ->
                PitchPosition.staysShortOfNeighbor 8 neighbors (shifted 8)
                    |> Expect.equal False
        , test "a flat short of the neighbor below is allowed" <|
            \_ ->
                PitchPosition.staysShortOfNeighbor -6 neighbors (shifted -6)
                    |> Expect.equal True
        , test "a flat reaching the neighbor below is not allowed" <|
            \_ ->
                PitchPosition.staysShortOfNeighbor -8 neighbors (shifted -8)
                    |> Expect.equal False
        , test "a sharp with no neighbor above is not allowed" <|
            \_ ->
                PitchPosition.staysShortOfNeighbor 2
                    { neighbors | above = Nothing }
                    (shifted 2)
                    |> Expect.equal False
        , test "a flat with no neighbor below is not allowed" <|
            \_ ->
                PitchPosition.staysShortOfNeighbor -2
                    { neighbors | below = Nothing }
                    (shifted -2)
                    |> Expect.equal False
        , test "only the neighbor in the direction of inflection matters" <|
            \_ ->
                PitchPosition.staysShortOfNeighbor 2
                    { neighbors | below = Nothing }
                    (shifted 2)
                    |> Expect.equal True
        ]


pitchTests : Test
pitchTests =
    describe "Pitch Tests"
        [ describe "Scale Encode/Decode Tests"
            [ test "Scale.encode/decode roundtrip for Diatonic" <|
                \_ ->
                    SoftDiatonic
                        |> Scale.encode
                        |> Scale.decode
                        |> Expect.equal (Ok SoftDiatonic)
            , test "Scale.encode/decode roundtrip for Enharmonic" <|
                \_ ->
                    HardDiatonic
                        |> Scale.encode
                        |> Scale.decode
                        |> Expect.equal (Ok HardDiatonic)
            , test "Scale.encode/decode roundtrip for SoftChromatic" <|
                \_ ->
                    SoftChromatic
                        |> Scale.encode
                        |> Scale.decode
                        |> Expect.equal (Ok SoftChromatic)
            , test "Scale.encode/decode roundtrip for HardChromatic" <|
                \_ ->
                    HardChromatic
                        |> Scale.encode
                        |> Scale.decode
                        |> Expect.equal (Ok HardChromatic)
            , test "Scale.decode returns error for invalid input" <|
                \_ ->
                    Scale.decode "invalid"
                        |> Result.toMaybe
                        |> Expect.equal Nothing
            , test "Scale.encode produces the expected string for each scale" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal "ds" (Scale.encode SoftDiatonic)
                        , \_ -> Expect.equal "dh" (Scale.encode HardDiatonic)
                        , \_ -> Expect.equal "cs" (Scale.encode SoftChromatic)
                        , \_ -> Expect.equal "ch" (Scale.encode HardChromatic)
                        ]
                        ()
            ]
        , describe "EncodeWithScale/DecodeWithScale Roundtrip Tests"
            [ describe "Natural Pitches With Scale"
                (List.concatMap
                    (\scale ->
                        List.map
                            (\degree ->
                                let
                                    pitch =
                                        Pitch.natural degree
                                in
                                test (Scale.name scale ++ " Natural " ++ Pitch.toString pitch) <|
                                    \_ ->
                                        pitch
                                            |> Pitch.encode scale
                                            |> Pitch.decode
                                            |> Expect.equal (Ok ( scale, pitch ))
                            )
                            Degree.gamutList
                    )
                    Scale.all
                )
            , describe "Inflected Pitches With Scale"
                (List.concatMap
                    (\scale ->
                        List.concatMap
                            (\degree ->
                                List.filterMap
                                    (\accidental ->
                                        Pitch.inflected scale accidental degree
                                            |> Result.toMaybe
                                            |> Maybe.map
                                                (\pitch ->
                                                    test (Scale.name scale ++ " " ++ Pitch.toString pitch) <|
                                                        \_ ->
                                                            pitch
                                                                |> Pitch.encode scale
                                                                |> Pitch.decode
                                                                |> Expect.equal (Ok ( scale, pitch ))
                                                )
                                    )
                                    Accidental.all
                            )
                            Degree.gamutList
                    )
                    Scale.all
                )
            ]
        , describe "Decode Tests - Scale and Pitch Recovery"
            [ test "Decode correctly extracts both scale and pitch" <|
                \_ ->
                    let
                        scale =
                            SoftDiatonic

                        pitch =
                            Pitch.natural Degree.Pa
                    in
                    pitch
                        |> Pitch.encode scale
                        |> Pitch.decode
                        |> Expect.equal (Ok ( scale, pitch ))
            , test "Decode preserves both scale and pitch when inflected" <|
                \_ ->
                    let
                        scale =
                            SoftChromatic

                        pitch =
                            Pitch.inflected scale (Transient Sharp4) Degree.Di |> Result.withDefault (Pitch.natural Degree.Di)
                    in
                    pitch
                        |> Pitch.encode scale
                        |> Pitch.decode
                        |> Expect.equal (Ok ( scale, pitch ))
            ]
        , describe "Decode Error Cases"
            [ test "Decode returns error for invalid scale code" <|
                \_ ->
                    "invalid|n|Pa"
                        |> Pitch.decode
                        |> Result.toMaybe
                        |> Expect.equal Nothing
            , test "Decode returns error for invalid format" <|
                \_ ->
                    "ds"
                        |> Pitch.decode
                        |> Result.toMaybe
                        |> Expect.equal Nothing
            , test "Decode returns error for invalid degree in pitch" <|
                \_ ->
                    "ds|n|invalid"
                        |> Pitch.decode
                        |> Result.toMaybe
                        |> Expect.equal Nothing
            , test "Decode returns error for invalid accidental in pitch" <|
                \_ ->
                    "ds|i|Pa|invalid"
                        |> Pitch.decode
                        |> Result.toMaybe
                        |> Expect.equal Nothing
            , test "Decode returns error for incompatible accidental" <|
                \_ ->
                    -- Attempting to use an accidental that isn't valid for the scale/degree
                    "ds|i|Pa|f8"
                        |> Pitch.decode
                        |> Result.toMaybe
                        |> Expect.equal Nothing
            ]
        ]
