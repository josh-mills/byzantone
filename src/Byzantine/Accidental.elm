module Byzantine.Accidental exposing
    ( Accidental(..), Attraction(..), Ajem(..), all, allFlats, allSharps
    , AccidentalEffect(..), effect
    , raiseWithin, lowerWithin
    , moriaAdjustment, toString, fromString
    )

{-| Accidentals: the sharps and flats that inflect a pitch, each by a number of
moria.

An accidental is either `Permanent` or `Transient`. Permanent accidentals are
currently treated as fthora in the view, but are not yet rendered; the only
one so far is `Ajem`. A transient accidental carries an `Attraction`: the sharp or flat
that temporarily inflects a pitch.


# Accidental

@docs Accidental, Attraction, Ajem, all, allFlats, allSharps


# Effect

@docs AccidentalEffect, effect


# Stepping

@docs raiseWithin, lowerWithin


# Conversion

@docs moriaAdjustment, toString, fromString

-}

import List.Extra


{-| An accidental that is either `Permanent`, carrying its `Ajem`, or
`Transient`, carrying its `Attraction`.

It may be better to model or describe this pattern as applying a Fthora.
The line in practice between a fthora and an accidental appears blurred.

Additionally, the Ajem will sometimes be placed on Ga, which has the effect
of raising Bou so it's 6 units beneath Ga. This presents a tricky data modeling
conundrum, because the effect of the accidental isn't upon the note on which it
is placed. We would need some way of expanding the data modeling of the effect
of the accidental. This could be useful, though, to accommodate shades (χρόαι).
These are similar to the permament accidental, but impact more than one pitch.

-}
type Accidental
    = Permanent Ajem
    | Transient Attraction


{-| The ajem, a permanent flat of 4 moria.
-}
type Ajem
    = Ajem


{-| A sharp (raises a pitch) or flat (lowers a pitch), named for its size in
moria.
-}
type Attraction
    = Sharp2
    | Sharp4
    | Sharp6
    | Sharp8
    | Flat2
    | Flat4
    | Flat6
    | Flat8


{-| Lists all accidentals in order of inflection, from `Flat8` through
`Sharp8`.
-}
all : List Accidental
all =
    List.map Transient
        [ Flat8, Flat6, Flat4, Flat2, Sharp2, Sharp4, Sharp6, Sharp8 ]


{-| Lists all flat accidentals in order from most flat to least flat.
-}
allFlats : List Accidental
allFlats =
    List.map Transient [ Flat8, Flat6, Flat4, Flat2 ]


{-| Lists all sharp accidentals in order from least sharp to most sharp.
-}
allSharps : List Accidental
allSharps =
    List.map Transient [ Sharp2, Sharp4, Sharp6, Sharp8 ]


{-| The nearest of the candidates that is higher than the given accidental,
without crossing natural: a flat only raises to a less-flat candidate, never to a
sharp. `Nothing` stands for natural, so it raises to the least sharp candidate.
Candidates need not be sorted.
-}
raiseWithin : List Accidental -> Maybe Accidental -> Maybe Accidental
raiseWithin candidates from =
    stepWithin 1 candidates from


{-| The nearest of the candidates that is lower than the given accidental,
without crossing natural: a sharp only lowers to a less-sharp candidate, never to
a flat. `Nothing` stands for natural, so it lowers to the least flat candidate.
Candidates need not be sorted.
-}
lowerWithin : List Accidental -> Maybe Accidental -> Maybe Accidental
lowerWithin candidates from =
    stepWithin -1 candidates from


{-| Step in a direction: `1` is up (toward sharper), `-1` is down.
-}
stepWithin : Int -> List Accidental -> Maybe Accidental -> Maybe Accidental
stepWithin direction candidates from =
    let
        start =
            Maybe.map moriaAdjustment from |> Maybe.withDefault 0

        isAhead candidate =
            let
                adjustment =
                    moriaAdjustment candidate
            in
            direction * (adjustment - start) > 0 && (start == 0 || (adjustment < 0) == (start < 0))
    in
    candidates
        |> List.filter isAhead
        |> List.Extra.minimumBy (\candidate -> direction * moriaAdjustment candidate)


{-| What an accidental does once placed on a degree.

  - `DirectApplication moria`: the accidental has been applied to the degree it
    sits on, and shifts the pitch position of that degree by the signed number
    of moria.

-}
type AccidentalEffect
    = DirectApplication Int


{-| The effect of an accidental, e.g., `DirectApplication -4` for the ajem or
`DirectApplication 2` for `Sharp2`.
-}
effect : Accidental -> AccidentalEffect
effect accidental =
    case accidental of
        Permanent Ajem ->
            DirectApplication -4

        Transient attraction ->
            DirectApplication (attractionMoria attraction)


{-| The signed size of an accidental in moria: positive for sharps, negative for
flats. This is the accidental's own nominal size, used for ordering and
direction; to find how an accidental changes a pitch, use `effect`.
-}
moriaAdjustment : Accidental -> Int
moriaAdjustment accidental =
    case effect accidental of
        DirectApplication moria ->
            moria


attractionMoria : Attraction -> Int
attractionMoria attraction =
    case attraction of
        Sharp2 ->
            2

        Sharp4 ->
            4

        Sharp6 ->
            6

        Sharp8 ->
            8

        Flat2 ->
            -2

        Flat4 ->
            -4

        Flat6 ->
            -6

        Flat8 ->
            -8


{-| A string representation: for a transient accidental, the moria adjustment
as a signed string, e.g., `"+2"` or `"-4"`; for the ajem, `"ajem"`, which keeps
it distinct from the transient flat of the same size. The inverse of
`fromString`.
-}
toString : Accidental -> String
toString accidental =
    case accidental of
        Permanent Ajem ->
            "ajem"

        Transient attraction ->
            let
                val =
                    attractionMoria attraction
            in
            if val > 0 then
                "+" ++ String.fromInt val

            else
                String.fromInt val


{-| Convert a string representation back to an Accidental. String must be in the
format "+N" or "-N" where N is a valid moria adjustment (2, 4, 6, or 8), or
"ajem".
-}
fromString : String -> Result String Accidental
fromString str =
    case str of
        "+2" ->
            Ok (Transient Sharp2)

        "+4" ->
            Ok (Transient Sharp4)

        "+6" ->
            Ok (Transient Sharp6)

        "+8" ->
            Ok (Transient Sharp8)

        "-2" ->
            Ok (Transient Flat2)

        "-4" ->
            Ok (Transient Flat4)

        "-6" ->
            Ok (Transient Flat6)

        "-8" ->
            Ok (Transient Flat8)

        "ajem" ->
            Ok (Permanent Ajem)

        _ ->
            Err ("Invalid accidental: " ++ str)
