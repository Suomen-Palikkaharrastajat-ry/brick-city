module City.Economy exposing
    ( ColourTier(..)
    , RebuildCost
    , basePartCost
    , colourTier
    , documentCost
    , documentVolume
    , partCost
    , partVolume
    , rebuildCost
    , refundPercent
    , tierMultiplierPercent
    , windowCount
    )

{-| Brick prices for Brick City's Sim mode, in nupit (studs).

A part costs its footprint in studs times its height in plates, times a
colour factor, plus a small extra for windows and detail pieces. The anchored
`41539.dat` baseplate is free. Rebuilding a lot pays for the bricks added and
refunds half the price of the bricks removed.

Sizes come from `LDraw.Connectivity.knownCatalogPart`, so every part in the
editor catalogue is priced without a hand-made price list.

-}

import Data
import Dict exposing (Dict)
import LDraw.Connectivity as Connectivity
import LDraw.Document as Document exposing (Document, Placement)
import Math.Vector3 as Vec3


{-| Price tier of an LDraw colour.
-}
type ColourTier
    = Common
    | Standard
    | Transparent


{-| Colours that cost the base price: black, white, light and dark bluish grey,
tan, dark tan and reddish brown.
-}
commonColours : List Int
commonColours =
    [ 0, 15, 71, 72, 19, 28, 70 ]


{-| Tier of an LDraw colour code. Transparent colours are those with alpha
below 1 in the LDraw colour table; unknown colours count as `Standard`.
-}
colourTier : Int -> ColourTier
colourTier code =
    if List.member code commonColours then
        Common

    else
        case Dict.get code Data.ldrawColors of
            Just c ->
                if c.alpha < 1.0 then
                    Transparent

                else
                    Standard

            Nothing ->
                Standard


{-| Colour factor in percent: 100, 150 or 200.
-}
tierMultiplierPercent : ColourTier -> Int
tierMultiplierPercent tier =
    case tier of
        Common ->
            100

        Standard ->
            150

        Transparent ->
            200


{-| Price for parts not in the connectivity table (e.g. in imported models).
-}
unknownPartCost : Int
unknownPartCost =
    4


{-| Fixed extras for windows and small detail pieces, which are cheap by size
but carry most of a building's character.
-}
partExtras : Dict String Int
partExtras =
    Dict.fromList
        [ ( "60592", 4 ) -- window 1 x 2 x 2
        , ( "60593", 4 ) -- window 1 x 2 x 3
        , ( "2877", 1 ) -- grille brick
        , ( "32828", 2 ) -- micro lamp / hydrant
        , ( "32607", 2 ) -- plant
        , ( "24866", 2 ) -- flower
        , ( "4589", 1 ) -- cone
        , ( "4740", 1 ) -- dish
        , ( "4070", 1 ) -- headlight brick
        ]


partKey : String -> String
partKey file =
    let
        lower =
            String.toLower (String.trim file)
    in
    if String.endsWith ".dat" lower then
        String.dropRight 4 lower

    else
        lower


isBaseplate : String -> Bool
isBaseplate file =
    partKey file == "41539"


{-| Price of a part in common colours, before the colour factor: studs of
footprint times plates of height (from its collision boxes), plus any extra.
At least 1. The baseplate is free.
-}
basePartCost : String -> Int
basePartCost file =
    if isBaseplate file then
        0

    else
        partVolume file + (Dict.get (partKey file) partExtras |> Maybe.withDefault 0)


{-| Size of a part in studs × plates, at least 1; the baseplate counts 0.
-}
partVolume : String -> Int
partVolume file =
    if isBaseplate file then
        0

    else
        case Connectivity.knownCatalogPart file of
            Just conn ->
                conn.boundingBoxes
                    |> List.map boxCost
                    |> List.sum
                    |> max 1

            Nothing ->
                unknownPartCost


{-| Built volume of a lot in studs × plates, without the baseplate.
-}
documentVolume : Document -> Int
documentVolume doc =
    Document.flattenedPlacements doc
        |> List.map (\p -> partVolume p.part)
        |> List.sum


{-| Number of window parts in a lot.
-}
windowCount : Document -> Int
windowCount doc =
    Document.flattenedPlacements doc
        |> List.filter (\p -> List.member (partKey p.part) windowParts)
        |> List.length


windowParts : List String
windowParts =
    [ "60592", "60593" ]


{-| Studs times plates of one collision box (LDU: 20 per stud, 8 per plate;
the stud bumps above `y = 0` are not counted).
-}
boxCost : Connectivity.BoundingBox3D -> Int
boxCost box =
    let
        lo =
            Vec3.toRecord box.min

        hi =
            Vec3.toRecord box.max

        dx =
            abs (hi.x - lo.x)

        dz =
            abs (hi.z - lo.z)

        dy =
            abs (hi.y - max 0 lo.y)

        studs v =
            max 1 (round (v / 20))
    in
    studs dx * studs dz * max 1 (round (dy / 8))


{-| Price of one part in one colour, in nupit.
-}
partCost : String -> Int -> Int
partCost file colour =
    let
        base =
            basePartCost file
    in
    (base * tierMultiplierPercent (colourTier colour) + 50) // 100


placementCost : Placement -> Int
placementCost p =
    partCost p.part p.color


{-| Total brick value of a lot's document.
-}
documentCost : Document -> Int
documentCost doc =
    Document.flattenedPlacements doc
        |> List.map placementCost
        |> List.sum


{-| Share of a removed brick's price paid back on rebuild.
-}
refundPercent : Int
refundPercent =
    50


{-| Cost of turning one lot document into another.

  - `added`: price of the bricks in `after` that were not in `before`
  - `refund`: half the price of the bricks in `before` that are gone
  - `net`: `added - refund`; negative means money back

Bricks are matched by part and colour, so moving a brick costs nothing.

-}
type alias RebuildCost =
    { added : Int
    , refund : Int
    , net : Int
    }


{-| See `RebuildCost`.
-}
rebuildCost : Document -> Document -> RebuildCost
rebuildCost before after =
    let
        countBricks doc =
            Document.flattenedPlacements doc
                |> List.foldl
                    (\p acc ->
                        Dict.update ( partKey p.part, p.color )
                            (\n -> Just (Maybe.withDefault 0 n + 1))
                            acc
                    )
                    Dict.empty

        beforeCounts =
            countBricks before

        afterCounts =
            countBricks after

        priced ( key, colour ) n =
            partCost key colour * n

        added =
            Dict.foldl
                (\k n acc ->
                    let
                        extra =
                            n - (Dict.get k beforeCounts |> Maybe.withDefault 0)
                    in
                    if extra > 0 then
                        acc + priced k extra

                    else
                        acc
                )
                0
                afterCounts

        removedValue =
            Dict.foldl
                (\k n acc ->
                    let
                        gone =
                            n - (Dict.get k afterCounts |> Maybe.withDefault 0)
                    in
                    if gone > 0 then
                        acc + priced k gone

                    else
                        acc
                )
                0
                beforeCounts

        refund =
            removedValue * refundPercent // 100
    in
    { added = added, refund = refund, net = added - refund }
