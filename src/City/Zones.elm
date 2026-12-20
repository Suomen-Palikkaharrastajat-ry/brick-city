module City.Zones exposing
    ( Zone(..)
    , capacity
    , hasRoadAccess
    , landValueFactor
    , landValueOf
    , pollutionOf
    , roadAccessSet
    , upkeep
    , zoneOf
    )

{-| What each lot of a Sim city is: a zone (residential, commercial or
industrial) that houses people or jobs, or infrastructure that costs upkeep.

Pure analysis of a `CityGrid`; the monthly simulation is in `City.Sim`.
Phase 3 of `docs/sim-mode-plan.md`.

-}

import City.Economy as Economy
import City.Types exposing (CityGrid, ElementCategory(..), LotElement)
import Dict
import Set exposing (Set)


{-| The three zones of Sim mode.
-}
type Zone
    = ResidentialZone
    | CommercialZone
    | IndustrialZone


{-| The zone of a lot, if it is one. Roads, parks, canals, civic and custom
lots are not zones.
-}
zoneOf : LotElement -> Maybe Zone
zoneOf el =
    case el.category of
        Residential ->
            Just ResidentialZone

        Commercial ->
            Just CommercialZone

        Industrial ->
            Just IndustrialZone

        _ ->
            Nothing


{-| Most residents (residential) or jobs (commercial, industrial) a lot can
hold, from how much is built on it: built volume in studs × plates divided by
a zone factor, plus a bonus per window. 0 for lots that are not zones.
-}
capacity : LotElement -> Int
capacity el =
    let
        volume =
            Economy.documentVolume el.document

        windows =
            Economy.windowCount el.document
    in
    case zoneOf el of
        Just ResidentialZone ->
            volume // 4 + windows * 2

        Just CommercialZone ->
            volume // 6 + windows

        Just IndustrialZone ->
            volume // 5

        Nothing ->
            0


{-| Monthly upkeep of a lot in nupit: roads and services cost money to keep.
-}
upkeep : LotElement -> Int
upkeep el =
    case el.category of
        Road ->
            2

        Park ->
            1

        Waterfront ->
            1

        Civic ->
            3

        _ ->
            0


inGrid : CityGrid -> ( Int, Int ) -> Bool
inGrid city ( r, c ) =
    r >= 0 && c >= 0 && r < city.rows && c < city.cols


neighbours : ( Int, Int ) -> List ( Int, Int )
neighbours ( r, c ) =
    [ ( r - 1, c ), ( r + 1, c ), ( r, c - 1 ), ( r, c + 1 ) ]


{-| Road lots connected to the outside world: a road on the edge of the grid,
and every road joined to one through other roads (side by side, not
diagonally).
-}
connectedRoads : CityGrid -> Set ( Int, Int )
connectedRoads city =
    let
        roads =
            city.lots
                |> Dict.filter (\k el -> el.category == Road && inGrid city k)
                |> Dict.keys
                |> Set.fromList

        onEdge ( r, c ) =
            r == 0 || c == 0 || r == city.rows - 1 || c == city.cols - 1

        spread frontier seen =
            case frontier of
                [] ->
                    seen

                next :: rest ->
                    let
                        fresh =
                            neighbours next
                                |> List.filter (\n -> Set.member n roads && not (Set.member n seen))
                    in
                    spread (fresh ++ rest) (List.foldl Set.insert seen fresh)

        start =
            Set.filter onEdge roads
    in
    spread (Set.toList start) start


{-| Zone lots that touch a connected road. Computed once per month or view.
-}
roadAccessSet : CityGrid -> Set ( Int, Int )
roadAccessSet city =
    let
        connected =
            connectedRoads city
    in
    city.lots
        |> Dict.filter (\k el -> zoneOf el /= Nothing && inGrid city k)
        |> Dict.keys
        |> List.filter (\k -> List.any (\n -> Set.member n connected) (neighbours k))
        |> Set.fromList


{-| Whether the zone lot at `key` touches a connected road.
-}
hasRoadAccess : CityGrid -> ( Int, Int ) -> Bool
hasRoadAccess city key =
    Set.member key (roadAccessSet city)


{-| Manhattan distance between two lot coordinates.
-}
manhattan : ( Int, Int ) -> ( Int, Int ) -> Int
manhattan ( r1, c1 ) ( r2, c2 ) =
    abs (r1 - r2) + abs (c1 - c2)


{-| Industrial pollution affecting lot `(r, c)` from in-grid industrial lots at
Manhattan distance 1 (`0.35`) and 2 (`0.15`), clamped to `0.0..1.0`.
-}
pollutionOf : CityGrid -> ( Int, Int ) -> Float
pollutionOf city key =
    city.lots
        |> Dict.foldl
            (\otherKey el acc ->
                if el.category == Industrial && inGrid city otherKey then
                    case manhattan key otherKey of
                        1 ->
                            acc + 0.35

                        2 ->
                            acc + 0.15

                        _ ->
                            acc

                else
                    acc
            )
            0.0
        |> clamp 0.0 1.0


{-| Land value modifier for a lot from nearby parks, canals, industry and (for
commercial lots) nearby residential neighbours. Applies only to `Residential`
and `Commercial` lots; returns `0.0` for industrial and non-zone lots.
Clamped to `-0.6..0.6`.
-}
landValueOf : CityGrid -> ( Int, Int ) -> Float
landValueOf city key =
    case Dict.get key city.lots |> Maybe.andThen zoneOf of
        Just targetZone ->
            if targetZone == IndustrialZone then
                0.0

            else
                city.lots
                    |> Dict.foldl
                        (\otherKey el acc ->
                            if not (inGrid city otherKey) then
                                acc

                            else
                                let
                                    dist =
                                        manhattan key otherKey

                                    delta =
                                        case ( el.category, dist ) of
                                            ( Park, 1 ) ->
                                                0.25

                                            ( Park, 2 ) ->
                                                0.1

                                            ( Waterfront, 1 ) ->
                                                0.2

                                            ( Waterfront, 2 ) ->
                                                0.08

                                            ( Industrial, 1 ) ->
                                                -0.35

                                            ( Industrial, 2 ) ->
                                                -0.15

                                            ( Residential, 1 ) ->
                                                if targetZone == CommercialZone then
                                                    0.15

                                                else
                                                    0.0

                                            ( Residential, 2 ) ->
                                                if targetZone == CommercialZone then
                                                    0.05

                                                else
                                                    0.0

                                            _ ->
                                                0.0
                                in
                                acc + delta
                        )
                        0.0
                    |> clamp -0.6 0.6

        Nothing ->
            0.0


{-| Tax and desirability multiplier derived from `landValueOf`: `1.0 + landValue`,
so `0.4..1.6` for residential and commercial lots and `1.0` for everything else.
-}
landValueFactor : CityGrid -> ( Int, Int ) -> Float
landValueFactor city key =
    1.0 + landValueOf city key
