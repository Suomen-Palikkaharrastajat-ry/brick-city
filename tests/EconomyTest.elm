module EconomyTest exposing (suite)

{-| Brick prices and rebuild costs for Sim mode (`City.Economy`).
-}

import City.Economy as Economy exposing (ColourTier(..))
import City.Templates as Templates
import Expect
import LDraw.Document as Document exposing (Document)
import Test exposing (Test, describe, test)


black : Int
black =
    0


red : Int
red =
    4


transClear : Int
transClear =
    47


line : Int -> Float -> Float -> String -> String
line colour x y part =
    "1 " ++ String.fromInt colour ++ " " ++ String.fromFloat x ++ " " ++ String.fromFloat y ++ " 0 1 0 0 0 1 0 0 0 1 " ++ part


doc : List String -> Document
doc lines =
    Document.parse (String.join "\n" ("0 Test" :: line 71 0 0 "41539.dat" :: lines))


suite : Test
suite =
    describe "City.Economy"
        [ describe "base part prices (studs × plates)"
            [ test "1×1 plate costs 1" <|
                \_ -> Economy.basePartCost "3024.dat" |> Expect.equal 1
            , test "1×1 brick costs 3" <|
                \_ -> Economy.basePartCost "3005.dat" |> Expect.equal 3
            , test "2×4 brick costs 24" <|
                \_ -> Economy.basePartCost "3001.dat" |> Expect.equal 24
            , test "6×6 plate costs 36" <|
                \_ -> Economy.basePartCost "3958.dat" |> Expect.equal 36
            , test "the baseplate is free" <|
                \_ -> Economy.basePartCost "41539.dat" |> Expect.equal 0
            , test "part names are matched without case or .dat" <|
                \_ -> Economy.basePartCost "3001" |> Expect.equal (Economy.basePartCost "3001.DAT")
            , test "a window costs more than its size alone" <|
                \_ -> Economy.basePartCost "60592.dat" |> Expect.greaterThan 8
            , test "an unknown part still has a price" <|
                \_ -> Economy.basePartCost "no-such-part.dat" |> Expect.greaterThan 0
            ]
        , describe "colour tiers"
            [ test "black is common" <|
                \_ -> Economy.colourTier black |> Expect.equal Common
            , test "red is standard" <|
                \_ -> Economy.colourTier red |> Expect.equal Standard
            , test "trans-clear is transparent" <|
                \_ -> Economy.colourTier transClear |> Expect.equal Transparent
            , test "unknown colour codes count as standard" <|
                \_ -> Economy.colourTier 99999 |> Expect.equal Standard
            , test "a 2×4 brick costs 24 / 36 / 48 by tier" <|
                \_ ->
                    [ Economy.partCost "3001.dat" black
                    , Economy.partCost "3001.dat" red
                    , Economy.partCost "3001.dat" transClear
                    ]
                        |> Expect.equal [ 24, 36, 48 ]
            ]
        , describe "documents"
            [ test "an empty baseplate costs nothing" <|
                \_ -> Economy.documentCost (doc []) |> Expect.equal 0
            , test "a lot costs the sum of its bricks" <|
                \_ ->
                    doc [ line black 0 -24 "3001.dat", line red 40 -8 "3024.dat" ]
                        |> Economy.documentCost
                        |> Expect.equal (24 + 2)
            , test "every starter template has a positive price" <|
                \_ ->
                    Templates.all
                        |> List.filter (\t -> Economy.documentCost t.document <= 0)
                        |> List.map .id
                        |> Expect.equal []
            ]
        , describe "rebuild cost"
            [ test "adding bricks pays their full price" <|
                \_ ->
                    Economy.rebuildCost (doc []) (doc [ line black 0 -24 "3001.dat" ])
                        |> Expect.equal { added = 24, refund = 0, net = 24 }
            , test "removing bricks refunds half" <|
                \_ ->
                    Economy.rebuildCost (doc [ line black 0 -24 "3001.dat" ]) (doc [])
                        |> Expect.equal { added = 0, refund = 12, net = -12 }
            , test "moving a brick is free" <|
                \_ ->
                    Economy.rebuildCost (doc [ line black 0 -24 "3001.dat" ]) (doc [ line black 40 -24 "3001.dat" ])
                        |> .net
                        |> Expect.equal 0
            , test "recolouring pays the new colour and refunds half the old" <|
                \_ ->
                    Economy.rebuildCost (doc [ line black 0 -24 "3001.dat" ]) (doc [ line red 0 -24 "3001.dat" ])
                        |> Expect.equal { added = 36, refund = 12, net = 24 }
            ]
        ]
