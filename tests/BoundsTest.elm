module BoundsTest exposing (suite)

{-| Unit tests for microscale 8x8 lot bounds, height limit 32 enforcement,
grid math, starter template validity, and editor catalog connectivity.
-}

import City.Bounds as Bounds
import City.Editor as Editor
import City.Mesh as Mesh
import City.Render as Render
import City.Templates as Templates
import City.Types exposing (BoundsIssue(..), LotCoord, SimOverlay(..))
import Dict
import Expect
import Game.Quality exposing (QualityTier(..))
import LDraw.Connectivity as Connectivity
import LDraw.Document as Document
import Math.Matrix4 as Mat4
import Math.Vector3 as Vec3 exposing (vec3)
import Render.Camera as Camera
import Set
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "City.Bounds and 8x8 Microscale Rules"
        [ describe "Grid math"
            [ test "adjacent lots in 4x4 grid are spaced 160 LDU (8 studs) apart" <|
                \_ ->
                    let
                        a =
                            Bounds.lotWorldCenter 4 4 (LotCoord 0 0)

                        b =
                            Bounds.lotWorldCenter 4 4 (LotCoord 0 1)

                        c =
                            Bounds.lotWorldCenter 4 4 (LotCoord 1 0)
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 0.01) 160.0 (b.x - a.x)
                        , \_ -> Expect.within (Expect.Absolute 0.01) 160.0 (c.z - a.z)
                        , \_ -> Expect.within (Expect.Absolute 0.01) -240.0 a.x
                        , \_ -> Expect.within (Expect.Absolute 0.01) -240.0 a.z
                        ]
                        ()
            , test "clampGridSize restricts dimensions to 2..8" <|
                \_ ->
                    [ Bounds.clampGridSize 0, Bounds.clampGridSize 4, Bounds.clampGridSize 12 ]
                        |> Expect.equal [ 2, 4, 8 ]
            ]
        , describe "8x8 footprint and height 32 validation"
            [ test "empty 8x8 baseplate at origin is valid with height 0" <|
                \_ ->
                    let
                        doc =
                            Templates.emptyBaseplateDocument 71
                    in
                    Bounds.validateDocument doc
                        |> Expect.equal (Ok { heightPlates = 0, partCount = 1 })
            , test "stack reaching exactly 32 plates (256 LDU) passes validation" <|
                \_ ->
                    let
                        doc =
                            Document.parse
                                (String.join "\n"
                                    [ "1 71 0 0 0 1 0 0 0 1 0 0 0 1 41539.dat"
                                    , "1 15 0 -256 0 1 0 0 0 1 0 0 0 1 3024.dat"
                                    ]
                                )
                    in
                    Bounds.validateDocument doc
                        |> Expect.equal (Ok { heightPlates = 32, partCount = 2 })
            , test "stack at 33 plates (264 LDU) fails with ExceedsMaxHeight 33" <|
                \_ ->
                    let
                        doc =
                            Document.parse
                                (String.join "\n"
                                    [ "1 71 0 0 0 1 0 0 0 1 0 0 0 1 41539.dat"
                                    , "1 15 0 -264 0 1 0 0 0 1 0 0 0 1 3024.dat"
                                    ]
                                )
                    in
                    Bounds.validateDocument doc
                        |> Expect.equal (Err [ ExceedsMaxHeight 33 ])
            , test "part overhanging +X past +80 LDU fails with OutOfBoundsX" <|
                \_ ->
                    let
                        doc =
                            Document.parse
                                (String.join "\n"
                                    [ "1 71 0 0 0 1 0 0 0 1 0 0 0 1 41539.dat"
                                    , "1 4 90 -24 0 1 0 0 0 1 0 0 0 1 3005.dat"
                                    ]
                                )
                    in
                    case Bounds.validateDocument doc of
                        Err [ OutOfBoundsX _ maxX ] ->
                            Expect.greaterThan 80.5 maxX

                        other ->
                            Expect.fail ("Expected OutOfBoundsX, got " ++ Debug.toString other)
            , test "part overhanging -Z past -80 LDU fails with OutOfBoundsZ" <|
                \_ ->
                    let
                        doc =
                            Document.parse
                                (String.join "\n"
                                    [ "1 71 0 0 0 1 0 0 0 1 0 0 0 1 41539.dat"
                                    , "1 4 0 -24 -90 1 0 0 0 1 0 0 0 1 3005.dat"
                                    ]
                                )
                    in
                    case Bounds.validateDocument doc of
                        Err [ OutOfBoundsZ minZ _ ] ->
                            Expect.lessThan -80.5 minZ

                        other ->
                            Expect.fail ("Expected OutOfBoundsZ, got " ++ Debug.toString other)
            , test "part placed below baseplate fails with BelowBaseplate" <|
                \_ ->
                    let
                        doc =
                            Document.parse
                                (String.join "\n"
                                    [ "1 71 0 0 0 1 0 0 0 1 0 0 0 1 41539.dat"
                                    , "1 4 0 8 0 1 0 0 0 1 0 0 0 1 3005.dat"
                                    ]
                                )
                    in
                    case Bounds.validateDocument doc of
                        Err [ BelowBaseplate y ] ->
                            Expect.greaterThan 8.5 y

                        other ->
                            Expect.fail ("Expected BelowBaseplate, got " ++ Debug.toString other)
            , test "empty document fails with EmptyElement" <|
                \_ ->
                    Bounds.validateDocument Document.empty
                        |> Expect.equal (Err [ EmptyElement ])
            , test "violatingPlacementIds flags only the out-of-bounds placement" <|
                \_ ->
                    let
                        doc =
                            Document.parse
                                (String.join "\n"
                                    [ "1 71 0 0 0 1 0 0 0 1 0 0 0 1 41539.dat"
                                    , "1 15 10 -24 10 1 0 0 0 1 0 0 0 1 3005.dat"
                                    , "1 4 90 -24 0 1 0 0 0 1 0 0 0 1 3005.dat"
                                    ]
                                )
                    in
                    Bounds.violatingPlacementIds doc
                        |> Set.size
                        |> Expect.equal 1
            ]
        , describe "Starter templates and catalog"
            [ test "all 9 starter templates fit strictly within 8x8 bounds and height 32" <|
                \_ ->
                    Templates.all
                        |> List.map
                            (\tmpl ->
                                ( tmpl.id
                                , Bounds.validateDocument (Document.parse tmpl.ldrawText)
                                )
                            )
                        |> List.filterMap
                            (\( id, res ) ->
                                case res of
                                    Ok info ->
                                        if info.heightPlates <= 32 && info.partCount > 1 then
                                            Nothing

                                        else
                                            Just (id ++ " invalid metrics")

                                    Err errs ->
                                        Just (id ++ ": " ++ Debug.toString errs)
                            )
                        |> Expect.equal []
            , test "every curated microscale editor part has Connectivity metadata" <|
                \_ ->
                    Editor.parts
                        |> List.filter (\entry -> Connectivity.knownCatalogPart entry.file == Nothing)
                        |> List.map .file
                        |> Expect.equal []
            , test "Editor.dropMatrix and dropMatrixInCache place parts strictly inside 8x8x32 lot bounds" <|
                \_ ->
                    let
                        baseDoc =
                            Templates.emptyBaseplateDocument 71

                        nearEdgeDoc =
                            Document.parse
                                (String.join "\n"
                                    [ "1 71 0 0 0 1 0 0 0 1 0 0 0 1 41539.dat"
                                    , "1 4 70 -24 70 1 0 0 0 1 0 0 0 1 3005.dat"
                                    ]
                                )

                        edgeId =
                            Document.mainPlacements nearEdgeDoc
                                |> List.filter (\p -> not (Editor.isBaseplatePlacement p))
                                |> List.head
                                |> Maybe.map .id
                                |> Maybe.withDefault -1

                        checkDrop doc sel partFile =
                            let
                                m1 =
                                    Editor.dropMatrix doc sel partFile

                                m2 =
                                    Editor.dropMatrixInCache Dict.empty doc sel partFile

                                pos =
                                    Mat4.transform m1 (vec3 0 0 0) |> Vec3.toRecord
                            in
                            Expect.all
                                [ \_ -> Expect.equal m1 m2
                                , \_ -> Expect.atLeast -80.5 pos.x
                                , \_ -> Expect.atMost 80.5 pos.x
                                , \_ -> Expect.atLeast -80.5 pos.z
                                , \_ -> Expect.atMost 80.5 pos.z
                                , \_ -> Expect.atLeast -256.5 pos.y
                                , \_ -> Expect.atMost 8.5 pos.y
                                ]
                                ()
                    in
                    Expect.all
                        [ \_ -> checkDrop baseDoc Set.empty "3005.dat"
                        , \_ -> checkDrop nearEdgeDoc (Set.singleton edgeId) "3001.dat"
                        ]
                        ()
            ]
        , describe "In-world lot builder camera alignment and exclusion"
            [ test "worldCameraForLot matches lotModelMatrix transform for all 4 rotations" <|
                \_ ->
                    let
                        city =
                            Templates.blankCity "Test" 4 4

                        coord =
                            LotCoord 1 2

                        center =
                            Bounds.lotWorldCenter city.cols city.rows coord

                        baseCam =
                            Camera.init

                        localCam =
                            { baseCam
                                | azimuth = 0.62
                                , elevation = 0.48
                                , distance = 280.0
                                , target = vec3 15.0 24.0 -10.0
                            }

                        checkRot rot =
                            let
                                m =
                                    Render.lotModelMatrix center.x center.z rot

                                worldCam =
                                    Render.worldCameraForLot city coord rot localCam

                                expectedEye =
                                    Mat4.transform m (Camera.position localCam)

                                expectedTarget =
                                    Mat4.transform m (Camera.lookTarget localCam)
                            in
                            Expect.all
                                [ \_ -> Expect.within (Expect.Absolute 1.0e-4) 0 (Vec3.distance expectedEye (Camera.position worldCam))
                                , \_ -> Expect.within (Expect.Absolute 1.0e-4) 0 (Vec3.distance expectedTarget (Camera.lookTarget worldCam))
                                ]
                                ()
                    in
                    Expect.all
                        [ \_ -> checkRot 0
                        , \_ -> checkRot 1
                        , \_ -> checkRot 2
                        , \_ -> checkRot 3
                        ]
                        ()
            , test "buildCityEntities with excludeLot omits the edited lot" <|
                \_ ->
                    let
                        city =
                            Templates.blankCity "Test" 2 2

                        cam =
                            Render.resetCameraForCity city 600

                        allEntities =
                            Render.buildCityEntities
                                { city = city
                                , meshes = Mesh.empty
                                , camera = cam
                                , selectedLot = Just (LotCoord 0 0)
                                , hoveredLot = Nothing
                                , excludeLot = Nothing
                                , peers = []
                                , mySlot = 0
                                , warnLots = []
                                , overlay = NoOverlay
                                , time = 0
                                , width = 800
                                , height = 600
                                , quality = High
                                , renderScale = 1.0
                                }

                        excludedEntities =
                            Render.buildCityEntities
                                { city = city
                                , meshes = Mesh.empty
                                , camera = cam
                                , selectedLot = Just (LotCoord 0 0)
                                , hoveredLot = Nothing
                                , excludeLot = Just (LotCoord 0 0)
                                , peers = []
                                , mySlot = 0
                                , warnLots = []
                                , overlay = NoOverlay
                                , time = 0
                                , width = 800
                                , height = 600
                                , quality = High
                                , renderScale = 1.0
                                }
                    in
                    Expect.lessThan (List.length allEntities) (List.length excludedEntities)
            ]
        ]
