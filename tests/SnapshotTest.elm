module SnapshotTest exposing (suite)

{-| Unit tests for Brick City's path-traced rendering support (both City View
and the 8x8 Lot Editor), built on `Studio.Snapshot` and `City.Render`.
-}

import City.Bounds as Bounds
import City.Mesh as Mesh exposing (MeshCache)
import City.Render as Render
import City.Stats as Stats
import City.Templates as Templates
import City.Types exposing (CityGrid, CityRoom, ElementCategory(..), LotCoord, LotElement, RoomConnection(..), RoomRole(..), SimOverlay(..), hashLdrawText)
import Dict
import Expect
import Game.Quality exposing (QualityTier(..))
import Html
import Html.Attributes as Attr
import I18n exposing (Language(..))
import LDraw.Document as Document
import LDraw.Parser as Parser
import LDraw.Resolve as Resolve exposing (PartCache, PartStatus(..))
import LDraw.Types
import Main
import Pages.Build as Build
import Pages.CityView as CityView exposing (CityMenuModal(..))
import Render.Snapshot as RenderSnapshot
import Studio.Core as Core
import Studio.Snapshot as Snapshot
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Viewport


{-| Minimal single-triangle LDraw part using inheriting colour 16.
-}
mockPartLines : List LDraw.Types.LDrawLine
mockPartLines =
    Parser.parseFile
        "0 BFC CERTIFY CCW\n3 16 0 0 0 20 0 0 0 0 20"


mockPartCache : PartCache
mockPartCache =
    Resolve.initCache
        |> Dict.insert "41539.dat" (Loaded mockPartLines)
        |> Dict.insert "3005.dat" (Loaded mockPartLines)


baseFlags : Main.Flags
baseFlags =
    { savedAudioMuted = False
    , savedCityJson = ""
    , savedCitySavedAt = 0
    , initialRoomId = ""
    , ldrawBase = "/raw"
    , ldrawFallbackBase = "/raw"
    , initialHash = "#city"
    , predecodedInitialBytes = Nothing
    , language = "en"
    , supportsPointerEvents = True
    , baseUrl = "https://kaupunki.palikkaharrastajat.fi/"
    , coarsePointer = False
    , qualityMode = "auto"
    , qualityTier = "high"
    , devicePixelRatio = 1.0
    , safeMode = False
    }


initCityMain : Main.Model
initCityMain =
    let
        ( m0, _ ) =
            Main.init baseFlags

        ( m1, _ ) =
            Main.update Main.StartNewCity m0
    in
    m1


initBuildModel : Build.Model
initBuildModel =
    Build.init
        { ldrawBase = "/raw"
        , ldrawFallbackBase = "/raw"
        , supportsPointerEvents = True
        , language = En
        , width = 1280
        , height = 800
        }
        (LotCoord 0 0)
        { name = "Tower"
        , category = Residential
        , templateId = Nothing
        , document = Templates.emptyBaseplateDocument 71
        }
        |> Tuple.first


cityActions : CityView.Actions ()
cityActions =
    { onOpenMainMenu = ()
    , onCityNameChanged = \_ -> ()
    , onResizeGrid = \_ -> ()
    , onPointerDown = \_ _ _ _ _ -> ()
    , onPointerMove = \_ _ _ -> ()
    , onPointerUp = \_ _ _ -> ()
    , onPointerCancel = \_ -> ()
    , onDoubleClick = \_ _ -> ()
    , onWheel = \_ -> ()
    , onGlobePress = \_ -> ()
    , onGlobeMove = \_ -> ()
    , onGlobeRelease = ()
    , onGlobeZoom = \_ -> ()
    , onGlobeZoomDone = ()
    , onGlobeReset = ()
    , onSetCameraMode = \_ -> ()
    , onEditSelectedLot = ()
    , onRotateSelectedLot = ()
    , onCopySelectedLot = ()
    , onPasteSelectedLot = ()
    , onClearSelectedLot = ()
    , onStampTemplate = \_ -> ()
    , onToggleLotTemplates = ()
    , onDeselectLot = ()
    , onToggleModal = \_ -> ()
    , onHostRoom = ()
    , onJoinRoom = ()
    , onLeaveRoom = ()
    , onRoomCodeInput = \_ -> ()
    , onCopyRoomLink = ()
    , onLoadStarterCity = ()
    , onNewEmptyCity = ()
    , onExportMpd = ()
    , onExportJson = ()
    , onImportJson = ()
    , onToggleLanguage = ()
    , onToggleMute = ()
    , onNoOp = ()
    , onSetSimSpeed = \_ -> ()
    , onCycleSimOverlay = ()
    , onTakeSimLoan = ()
    , onToggleSimMenu = ()
    , onOpenSnapshot = ()
    , onSnapshotMsg = \_ -> ()
    }


cityViewConfig : Snapshot.Model -> CityGrid -> Html.Html ()
cityViewConfig snap city =
    let
        solo : CityRoom
        solo =
            { roomId = ""
            , role = LocalSolo
            , status = Disconnected
            , mySlot = 1
            , myName = "Builder"
            , peers = []
            }
    in
    CityView.viewCity
        { city = city
        , stats = Stats.computeStats city
        , meshes = Mesh.empty
        , camera = Render.resetCameraForCity city 800
        , selectedLot = Just (LotCoord 0 0)
        , hoveredLot = Nothing
        , clipboard = Nothing
        , showLotTemplates = False
        , room = solo
        , roomCodeInput = ""
        , openModal = NoModal
        , toast = Nothing
        , audioMuted = False
        , language = En
        , baseUrl = "https://kaupunki.palikkaharrastajat.fi/"
        , time = 0
        , width = 1280
        , height = 800
        , quality = High
        , renderScale = 1.0
        , devicePixelRatio = 1.0
        , xboxConnected = False
        , templateCursor = 0
        , modalCursor = 0
        , simOverlay = NoOverlay
        , simMenuOpen = False
        , snapshot = snap
        , actions = cityActions
        }


suite : Test
suite =
    describe "Brick City Rendering Support"
        [ describe "City.Render.citySnapshotTriangles"
            [ test "flattens every empty and occupied lot with 14-float stride and accurate finish codes" <|
                \_ ->
                    let
                        -- Occupied lot with one solid plate (color 2) and one trans-light-blue brick (color 43)
                        ldraw : String
                        ldraw =
                            String.join "\n"
                                [ "0 FILE glass-tower.ldr"
                                , "0 BFC CERTIFY CCW"
                                , "1 2 0 0 0 1 0 0 0 1 0 0 0 1 41539.dat"
                                , "1 43 0 -24 0 1 0 0 0 1 0 0 0 1 3005.dat"
                                ]

                        el : LotElement
                        el =
                            { id = "lot-0-0"
                            , name = "Glass Tower"
                            , category = Commercial
                            , ldrawText = ldraw
                            , document = Document.parse ldraw
                            , contentHash = hashLdrawText ldraw
                            , templateId = Nothing
                            , rotation = 1
                            , updatedAt = 1
                            , updatedBy = "Builder"
                            , partCount = 2
                            , heightPlates = 4
                            }

                        blank : CityGrid
                        blank =
                            Templates.blankCity "Mini" 2 2

                        city : CityGrid
                        city =
                            { blank | lots = Dict.singleton ( 0, 0 ) el }

                        refreshed : { meshes : MeshCache, cache : PartCache, fetch : List String }
                        refreshed =
                            Mesh.refreshMeshes city mockPartCache Mesh.empty

                        tris : List Float
                        tris =
                            Render.citySnapshotTriangles city refreshed.cache refreshed.meshes

                        -- 2x2 grid: 1 occupied lot (2 placements) + 3 empty lots (1 placement each) = 5 triangles
                        expectedTriCount : Int
                        expectedTriCount =
                            5

                        materials : List Float
                        materials =
                            List.range 0 (expectedTriCount - 1)
                                |> List.filterMap
                                    (\i ->
                                        tris
                                            |> List.drop (i * RenderSnapshot.floatsPerTriangle + 13)
                                            |> List.head
                                    )
                    in
                    Expect.all
                        [ \_ -> Expect.equal (expectedTriCount * RenderSnapshot.floatsPerTriangle) (List.length tris)
                        , \_ -> Expect.equal True (List.member 1.0 materials)
                        , \_ -> Expect.equal True (List.member 0.0 materials)
                        ]
                        ()
            , test "places lot triangles at lot world center with quarter-turn rotation" <|
                \_ ->
                    let
                        blank : CityGrid
                        blank =
                            Templates.blankCity "Mini" 2 2

                        refreshed : { meshes : MeshCache, cache : PartCache, fetch : List String }
                        refreshed =
                            Mesh.refreshMeshes blank mockPartCache Mesh.empty

                        tris : List Float
                        tris =
                            Render.citySnapshotTriangles blank refreshed.cache refreshed.meshes

                        center00 : { x : Float, z : Float }
                        center00 =
                            Bounds.lotWorldCenter 2 2 (LotCoord 0 0)

                        firstX : Float
                        firstX =
                            List.head tris |> Maybe.withDefault 0

                        firstZ : Float
                        firstZ =
                            tris |> List.drop 2 |> List.head |> Maybe.withDefault 0
                    in
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 1.0e-4) center00.x firstX
                        , \_ -> Expect.within (Expect.Absolute 1.0e-4) center00.z firstZ
                        ]
                        ()
            ]
        , describe "City View camera overlay"
            [ test "renders city-render-button when closed and hides HUD when open" <|
                \_ ->
                    let
                        city : CityGrid
                        city =
                            Templates.defaultStarterCity En

                        closedHtml : Query.Single ()
                        closedHtml =
                            Query.fromHtml (cityViewConfig Snapshot.init city)

                        openedHtml : Query.Single ()
                        openedHtml =
                            Query.fromHtml (cityViewConfig (Snapshot.open { filename = "city-render.png" }) city)
                    in
                    Expect.all
                        [ \_ -> closedHtml |> Query.has [ Selector.attribute (Attr.attribute "data-testid" "city-render-button") ]
                        , \_ -> closedHtml |> Query.has [ Selector.attribute (Attr.attribute "data-testid" "city-top-hud") ]
                        , \_ -> openedHtml |> Query.hasNot [ Selector.attribute (Attr.attribute "data-testid" "city-top-hud") ]
                        , \_ -> openedHtml |> Query.hasNot [ Selector.attribute (Attr.attribute "data-testid" "city-bottom-bar") ]
                        , \_ -> openedHtml |> Query.has [ Selector.attribute (Attr.attribute "data-testid" "snapshot-camera") ]
                        ]
                        ()
            , test "framing keeps camera zoom live, suppresses lot selection, locks while rendering, and closes on Escape" <|
                \_ ->
                    let
                        m0 : Main.Model
                        m0 =
                            initCityMain

                        ( opened, _ ) =
                            Main.update Main.OpenCitySnapshot m0

                        beforeDist : Float
                        beforeDist =
                            opened.camera.distance

                        ( zoomed, _ ) =
                            Main.update (Main.CanvasWheel 120) opened

                        ( rendering, _ ) =
                            Main.update (Main.CitySnapshotMsg Snapshot.StartRender) zoomed

                        ( lockedWheel, _ ) =
                            Main.update (Main.CanvasWheel 120) rendering

                        ( escaped, _ ) =
                            Main.update (Main.KeyDown "Escape") lockedWheel
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (Snapshot.isFraming opened.snapshot)
                        , \_ -> Expect.notWithin (Expect.Absolute 1.0e-6) beforeDist zoomed.camera.distance
                        , \_ -> Expect.equal True (Snapshot.isRendering rendering.snapshot)
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) zoomed.camera.distance lockedWheel.camera.distance
                        , \_ -> Expect.equal False (Snapshot.isOpen escaped.snapshot)
                        ]
                        ()
            ]
        , describe "Lot Editor camera overlay"
            [ test "renders builder-render-button when closed and hides builder HUD & expands viewport when open" <|
                \_ ->
                    let
                        m0 : Build.Model
                        m0 =
                            initBuildModel

                        ( opened, _, _ ) =
                            Build.update Build.OpenSnapshot m0

                        ( rendering, _, _ ) =
                            Build.update (Build.SnapshotMsg Snapshot.StartRender) opened

                        beforeDist : Float
                        beforeDist =
                            opened.studio.viewport.camera.distance

                        ( zoomedFraming, _, _ ) =
                            Build.update (Build.StudioMsg (Core.ViewportMsg (Viewport.Wheel 120))) opened

                        ( lockedRendering, _, _ ) =
                            Build.update (Build.StudioMsg (Core.ViewportMsg (Viewport.Wheel 120))) rendering

                        ( closed, _, _ ) =
                            Build.update (Build.SnapshotMsg Snapshot.Close) lockedRendering
                    in
                    Expect.all
                        [ \_ ->
                            Query.fromHtml (Build.view m0)
                                |> Query.has [ Selector.attribute (Attr.attribute "data-testid" "builder-render-button") ]
                        , \_ ->
                            Query.fromHtml (Build.view opened)
                                |> Query.hasNot [ Selector.attribute (Attr.attribute "data-testid" "builder-topbar") ]
                        , \_ ->
                            Query.fromHtml (Build.view opened)
                                |> Query.has [ Selector.attribute (Attr.attribute "data-testid" "snapshot-camera") ]
                        , \_ -> Expect.equal 800 opened.studio.viewport.height
                        , \_ -> Expect.notWithin (Expect.Absolute 1.0e-6) beforeDist zoomedFraming.studio.viewport.camera.distance
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) beforeDist lockedRendering.studio.viewport.camera.distance
                        , \_ -> Expect.lessThan 800 closed.studio.viewport.height
                        ]
                        ()
            ]
        ]
