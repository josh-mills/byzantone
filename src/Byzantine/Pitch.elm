module Byzantine.Pitch exposing
    ( Pitch
    , natural, inflected, from, applyAccidental, affectedBy
    , PitchString, encode, decode
    , unwrapDegree, unwrapAccidental
    , isInflected, toString, position, compare
    )

{-| Pitch representation and operations.

In actual practice, this will need to be based on the tetrachord for a given
mode, not a fixed position based merely on the scale. So there will be
additional complexity that we'll need to model somehow. The same with with
attractions and inflections.


# Pitch

@docs Pitch


## Construct

@docs natural, inflected, from, applyAccidental, affectedBy


## Encode

@docs PitchString, encode, decode


## Unwrap

@docs unwrapDegree, unwrapAccidental


## Misc

@docs isInflected, toString, position, compare

-}

import Byzantine.Accidental as Accidental exposing (Accidental)
import Byzantine.Degree as Degree exposing (Degree)
import Byzantine.PitchPosition as PitchPosition exposing (PitchPosition)
import Byzantine.Scale as Scale exposing (Scale)
import Tuple.Trio as Trio


{-| A degree, along with what determines its position:

  - `Natural`: nothing; the degree is at its natural position in the scale.

  - `Inflected`: an accidental placed on the degree itself.

  - `Affected`: an accidental placed on a _different_ degree shifts this one by
    a number of moria (for example, the ajem on Γα raises Βου).

Use `affectedBy` to construct an `Affected` pitch.

-}
type Pitch
    = Natural Degree
    | Inflected Accidental Degree
    | Affected Int Degree



-- ENCODE


{-| String-encoded representation of a pitch within a scale.
-}
type alias PitchString =
    String


{-| Encode both a scale and pitch into a combined string representation. This
allows decoding without a separate scale argument.
-}
encode : Scale -> Pitch -> PitchString
encode scale pitch =
    (case pitch of
        Natural degree ->
            [ "n", Degree.toString degree ]

        Inflected accidental degree ->
            [ "i", Degree.toString degree, Accidental.toString accidental ]

        Affected moria degree ->
            [ "a"
            , Degree.toString degree
            , String.fromInt moria
            , noAccidentalCode
            ]
    )
        |> (::) (Scale.encode scale)
        |> String.join "|"


{-| Decode a string representation that contains both scale and pitch
information. The string must be in the format:

  - "<scale>|n|<degree>" for natural pitches

  - "<scale>|i|<degree>|<accidental>" for inflected pitches

  - "<scale>|a|<degree>|<moria>|<accidental>" for pitches affected by an
    accidental on another degree, where <accidental> is "none" if there is no
    accidental on the degree itself

where <scale> is one of the codes defined in Scale.encode.

-}
decode : PitchString -> Result String ( Scale, Pitch )
decode pitchString =
    case String.split "|" pitchString of
        [ scaleCode, "n", degreeStr ] ->
            Result.map2 Tuple.pair
                (Scale.decode scaleCode)
                (Degree.fromString degreeStr
                    |> Result.map Natural
                )

        [ scaleCode, "i", degreeStr, accidentalStr ] ->
            Result.map3 Trio.intrine
                (Scale.decode scaleCode)
                (Degree.fromString degreeStr)
                (Accidental.fromString accidentalStr)
                |> Result.andThen
                    (\( scale, degree, accidental ) ->
                        inflected scale accidental degree
                            |> Result.map (Tuple.pair scale)
                    )

        [ scaleCode, "a", degreeStr, moriaStr, accidentalStr ] ->
            Result.map3 Trio.intrine
                (Scale.decode scaleCode)
                (Degree.fromString degreeStr)
                (String.toInt moriaStr
                    |> Result.fromMaybe ("Invalid shift in moria: " ++ moriaStr)
                )
                |> Result.andThen
                    (\( scale, degree, moria ) ->
                        decodeOwnAccidental scale degree accidentalStr
                            |> Result.map (affectedBy moria >> Tuple.pair scale)
                    )

        _ ->
            Err ("Invalid format for scale and pitch: " ++ pitchString)


noAccidentalCode : String
noAccidentalCode =
    "none"


decodeOwnAccidental : Scale -> Degree -> String -> Result String Pitch
decodeOwnAccidental scale degree accidentalStr =
    if accidentalStr == noAccidentalCode then
        Ok (Natural degree)

    else
        Accidental.fromString accidentalStr
            |> Result.andThen (\accidental -> inflected scale accidental degree)



-- CONSTRUCT


{-| Construct a `Pitch`, which _may_ be inflected. If the degree cannot support
the accidental within the scale, this will default to a natural pitch.
-}
from : Scale -> Maybe Accidental -> Degree -> Pitch
from scale maybeAccidental degree =
    case maybeAccidental of
        Just accidental ->
            if PitchPosition.isValidInflection scale accidental degree then
                Inflected accidental degree

            else
                Natural degree

        Nothing ->
            Natural degree


{-| Wrap a degree as a `Natural` pitch.
-}
natural : Degree -> Pitch
natural degree =
    Natural degree


{-| Wrap a degree as an `Inflected` pitch.
-}
inflected : Scale -> Accidental -> Degree -> Result String Pitch
inflected scale accidental degree =
    if PitchPosition.isValidInflection scale accidental degree then
        Ok (Inflected accidental degree)

    else
        Err
            (Scale.name scale
                ++ " "
                ++ Degree.toString degree
                ++ " cannot support a "
                ++ Accidental.toString accidental
                ++ " accidental."
            )


{-| Apply the accidental to the given pitch. This will evaluate to Natural
if the accidental is not valid for that degree within the given scale, or if
it is `Nothing`. Any effect of an accidental on another degree is dropped (see
`affectedBy`).
-}
applyAccidental : Scale -> Pitch -> Maybe Accidental -> Pitch
applyAccidental scale pitch maybeAccidental =
    let
        degree =
            unwrapDegree pitch
    in
    case maybeAccidental of
        Nothing ->
            Natural degree

        Just accidental ->
            if PitchPosition.isValidInflection scale accidental degree then
                Inflected accidental degree

            else
                Natural degree


{-| ~~The pitch, further affected by the accidentals placed on other degrees,
which shift it by a signed number of moria. For example, the ajem placed on Γα
shifts Βου by 2 moria. Any accidental placed on the degree itself is kept, and
the shifts accumulate. A total shift of zero leaves a `Natural` or `Inflected`
pitch.~~

TODO: Initial (AI) implentation assumed that a pitch could both have its own
accidental plus be affected by another. The double effect has been removed, but
this function remains. I'd like to see if we could improve the API to make it a
bit more theoretically consistent and elegant.

-}
affectedBy : Int -> Pitch -> Pitch
affectedBy moria pitch =
    let
        ( shiftSoFar, maybeAccidental, degree ) =
            case pitch of
                Natural degree_ ->
                    ( 0, Nothing, degree_ )

                Inflected accidental degree_ ->
                    ( 0, Just accidental, degree_ )

                Affected shiftSoFar_ degree_ ->
                    ( shiftSoFar_, Nothing, degree_ )

        totalShift =
            shiftSoFar + moria
    in
    case ( totalShift, maybeAccidental ) of
        ( 0, Nothing ) ->
            Natural degree

        ( 0, Just accidental ) ->
            Inflected accidental degree

        _ ->
            Affected totalShift degree



-- UNWRAP


unwrapDegree : Pitch -> Degree
unwrapDegree pitch =
    case pitch of
        Natural degree ->
            degree

        Inflected _ degree ->
            degree

        Affected _ degree ->
            degree


{-| The accidental placed on the pitch's own degree, if any. An accidental on a
different degree that affects the pitch is not included.
-}
unwrapAccidental : Pitch -> Maybe Accidental
unwrapAccidental pitch =
    case pitch of
        Natural _ ->
            Nothing

        Inflected accidental _ ->
            Just accidental

        Affected _ _ ->
            Nothing



-- MISC


{-| Is there an accidental placed on the pitch's own degree?
-}
isInflected : Pitch -> Bool
isInflected pitch =
    unwrapAccidental pitch /= Nothing


toString : Pitch -> String
toString pitch =
    case pitch of
        Natural degree ->
            Degree.toString degree

        Inflected accidental degree ->
            Degree.toString degree ++ " " ++ Accidental.toString accidental

        Affected moria degree ->
            Degree.toString degree
                ++ " (shifted "
                ++ (if moria > 0 then
                        "+"

                    else
                        ""
                   )
                ++ String.fromInt moria
                ++ ")"


{-| Get the pitch position in moria for the given pitch within a scale. This
reflects an accidental on the pitch's own degree, and any shift from accidentals
on other degrees that the pitch carries (see `affectedBy`).
-}
position : Scale -> Pitch -> PitchPosition
position scale pitch =
    let
        ownPosition =
            PitchPosition.pitchPosition scale (unwrapDegree pitch) (unwrapAccidental pitch)
    in
    case pitch of
        Affected moria _ ->
            PitchPosition.shift moria ownPosition

        _ ->
            ownPosition


{-| Compare two pitches within a scale by their pitch positions.
-}
compare : Scale -> Pitch -> Pitch -> Order
compare scale pitch1 pitch2 =
    PitchPosition.compare (position scale pitch1) (position scale pitch2)
