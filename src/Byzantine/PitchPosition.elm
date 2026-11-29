module Byzantine.PitchPosition exposing
    ( PitchPosition
    , pitchPosition, pitchPositionIn, shiftFromOthers, pitchPositions
    , shift, compare, isValidInflection, staysShortOfNeighborsIn, Neighbors, staysShortOfNeighbor, unwrap, toFloat
    )

{-| Pitch positions in moria. Di is fixed at 84.

In actual practice, this will need to be based on the tetrachord for a given
mode, not a fixed position based merely on the scale. So there will be
additional complexity that we'll need to model somehow. The same with with
attractions and inflections.


# Pitch Position

@docs PitchPosition
@docs pitchPosition, pitchPositionIn, shiftFromOthers, pitchPositions


## Functions

@docs shift, compare, isValidInflection, staysShortOfNeighborsIn, Neighbors, staysShortOfNeighbor, unwrap, toFloat

-}

import Array exposing (Array)
import Byzantine.Accidental as Accidental exposing (Accidental(..), AccidentalEffect(..), Ajem(..))
import Byzantine.Degree as Degree exposing (Degree(..))
import Byzantine.Scale exposing (Scale(..))
import Maybe.Extra


{-| Pitch Position in moria. Di is constant at 84.
-}
type PitchPosition
    = PitchPosition Int


{-| Unwrap a PitchPosition to get the Int value.
-}
unwrap : PitchPosition -> Int
unwrap (PitchPosition value) =
    value


{-| Convert a PitchPosition to a Float value.
-}
toFloat : PitchPosition -> Float
toFloat (PitchPosition value) =
    Basics.toFloat value


{-| Calculate the pitch position in moria for the given pitch, considering only
the accidental placed on that degree itself. Di is constant at 84.

An accidental placed on a different degree can affect this one (the ajem on Γα
raises Βου), and is not reflected here; see `shiftFromOthers` and
`pitchPositionIn` for that.

(We might want an advanced setting to use Ke for mode II instead as equivalent
to Di for other modes; see discussion in Melling.)

-}
pitchPosition : Scale -> Degree -> Maybe Accidental -> PitchPosition
pitchPosition scale degree maybeAccidental =
    case maybeAccidental of
        Just accidental ->
            shift (shiftTo degree accidental degree) (naturalPosition scale degree)

        Nothing ->
            naturalPosition scale degree


{-| Calculate the pitch position in moria of a degree, given the accidental
placed on each degree. This reflects the effect of every accidental on the
degree, including those placed on other degrees. For example, the ajem placed on
Γα raises the position of Βου, while Γα stays where it is.

The accidentals are taken as given: this does not check that they can be placed
on their degrees (see `isValidInflection`).

-}
pitchPositionIn : Scale -> (Degree -> Maybe Accidental) -> Degree -> PitchPosition
pitchPositionIn scale accidentalAt degree =
    pitchPosition scale degree (accidentalAt degree)
        |> shift (shiftFromOthers accidentalAt degree)


{-| The signed number of moria that the accidentals placed on _other_ degrees
shift a degree by. This is how the ajem placed on Γα raises Βου. The effect of
the accidental placed on the degree itself is not included.
-}
shiftFromOthers : (Degree -> Maybe Accidental) -> Degree -> Int
shiftFromOthers accidentalAt degree =
    List.foldl
        (\placedOn total ->
            case accidentalAt placedOn of
                Just accidental ->
                    total + shiftTo degree accidental placedOn

                Nothing ->
                    total
        )
        0
        (List.filter ((/=) degree) Degree.gamutList)


naturalPosition : Scale -> Degree -> PitchPosition
naturalPosition scale degree =
    pitchPositions scale
        |> Array.get (Degree.indexOf degree)
        -- tests ensure that the -1 sentinel value never occurs.
        |> Maybe.withDefault (PitchPosition -1)


{-| The degree an accidental affects when placed on a degree, and by how many
moria. This is `Nothing` if the affected degree is beyond the edge of the gamut.
-}
inflectionTarget : Accidental -> Degree -> Maybe ( Degree, Int )
inflectionTarget accidental placedOn =
    case Accidental.effect accidental placedOn of
        DirectApplication moria ->
            Just ( placedOn, moria )

        IndirectApplication { steps, moria } ->
            Degree.step placedOn steps
                |> Maybe.map (\affected -> ( affected, moria ))


{-| How many moria an accidental placed on a degree shifts the target degree.
-}
shiftTo : Degree -> Accidental -> Degree -> Int
shiftTo target accidental placedOn =
    case inflectionTarget accidental placedOn of
        Just ( affected, moria ) ->
            if affected == target then
                moria

            else
                0

        Nothing ->
            0


{-| Shift a pitch position by a signed number of moria.
-}
shift : Int -> PitchPosition -> PitchPosition
shift moria position =
    PitchPosition (unwrap position + moria)


{-| Compare two pitch positions and return an Order.
-}
compare : PitchPosition -> PitchPosition -> Order
compare position1 position2 =
    Basics.compare (unwrap position1) (unwrap position2)


{-| Get the pitch positions for a given scale.
-}
pitchPositions : Scale -> Array PitchPosition
pitchPositions scale =
    case scale of
        SoftDiatonic ->
            diatonicPitchPositions

        HardDiatonic ->
            enharmonicPitchPositions

        SoftChromatic ->
            softChromaticPitchPositions

        HardChromatic ->
            hardChromaticPitchPositions


diatonicPitchPositions : Array PitchPosition
diatonicPitchPositions =
    [ 0, 12, 24, 34, 42, 54, 64, 72, 84, 96, 106, 114, 126, 136, 144 ]
        |> Array.fromList
        |> Array.map PitchPosition


enharmonicPitchPositions : Array PitchPosition
enharmonicPitchPositions =
    [ 0, 12, 24, 30, 42, 54, 66, 72, 84, 96, 102, 114, 126, 138, 144 ]
        |> Array.fromList
        |> Array.map PitchPosition


{-| Michael Tsiappoutas gives slightly different positions for this: he shows 7
for the smaller steps rather than 8, and 9 rather than 10 for others. It may be
worth exploring this and providing this as an option, if this is a standard
tradition to reflect in the app.
-}
softChromaticPitchPositions : Array PitchPosition
softChromaticPitchPositions =
    [ 0, 8, 22, 30, 42, 50, 64, 72, 84, 92, 106, 114, 126, 134, 148 ]
        |> Array.fromList
        |> Array.map PitchPosition


hardChromaticPitchPositions : Array PitchPosition
hardChromaticPitchPositions =
    [ 0, 12, 18, 38, 42, 54, 60, 80, 84, 96, 102, 122, 126, 136, 144 ]
        |> Array.fromList
        |> Array.map PitchPosition



-- VALIDATION


{-| Given the scale, does it make sense for the proposed accidental be applied
to the given degree? An inflected pitch cannot be at or beyond the pitch
position of the next degree in the direction of inflection, where the inflected
pitch is the degree that the accidental affects (see `Accidental.effect`). The
ajem is further restricted to Ζω (`Zo` or `Zo_`) and Γα (`Ga` or `Ga_`) in the
soft diatonic scale.
-}
isValidInflection : Scale -> Accidental -> Degree -> Bool
isValidInflection scale accidental degree =
    isAllowedFor scale accidental degree
        && staysShortOfNaturalNeighbors scale accidental degree


{-| TODO: Ajem application validity should probably be domain-logic,
internal to Accidental.
-}
isAllowedFor : Scale -> Accidental -> Degree -> Bool
isAllowedFor scale accidental degree =
    case accidental of
        Permanent Ajem ->
            scale == SoftDiatonic && List.member degree [ Zo, Zo_, Ga, Ga_, Bou, Bou_ ]

        Transient _ ->
            True


staysShortOfNaturalNeighbors : Scale -> Accidental -> Degree -> Bool
staysShortOfNaturalNeighbors scale accidental degree =
    staysShortOfNeighborsIn
        (pitchPositionIn scale
            (\placedOn ->
                if placedOn == degree then
                    Just accidental

                else
                    Nothing
            )
        )
        accidental
        degree


{-| Given the position of every degree _with_ the accidental placed on the degree
(see `pitchPositionIn`), does every degree that the accidental affects remain
short of its neighbor in the direction of inflection? This is `False` if the
affected degree is beyond the edge of the gamut.

The caller decides what the positions reflect: `isValidInflection` uses natural
positions for all but the accidental being placed, while callers that track
applied accidentals can pass positions that reflect them.

-}
staysShortOfNeighborsIn : (Degree -> PitchPosition) -> Accidental -> Degree -> Bool
staysShortOfNeighborsIn positionOf accidental placedOn =
    case inflectionTarget accidental placedOn of
        Just ( affected, moria ) ->
            let
                neighborPosition step =
                    Degree.step affected step |> Maybe.map positionOf
            in
            staysShortOfNeighbor moria
                { below = neighborPosition -1, above = neighborPosition 1 }
                (positionOf affected)

        Nothing ->
            False


{-| The positions of the degrees immediately below and above a degree, if there
are any.
-}
type alias Neighbors =
    { below : Maybe PitchPosition
    , above : Maybe PitchPosition
    }


{-| Given the position of a degree _after_ it has been shifted by a signed number
of moria, does it remain short of the neighbor in the direction of the shift? A
sharpening shift is limited by the neighbor above, and a flattening shift by the
neighbor below. Only that neighbor matters. Where there is none, because the
degree is at the edge of the gamut, the shift is not allowed.
-}
staysShortOfNeighbor : Int -> Neighbors -> PitchPosition -> Bool
staysShortOfNeighbor moria neighbors shiftedPosition =
    if moria > 0 then
        Maybe.Extra.unwrap False
            (\above -> compare above shiftedPosition == GT)
            neighbors.above

    else
        Maybe.Extra.unwrap False
            (\below -> compare below shiftedPosition == LT)
            neighbors.below
