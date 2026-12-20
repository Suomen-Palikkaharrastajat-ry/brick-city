module City.Zones exposing
    ( Zone(..)
    , capacity
    , hasRoadAccess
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
