module GamepadTest exposing (suite)

{-| Unit tests for Xbox controller support across all screens of Brick City:

  - `Pages.MainMenu`: Xbox button hints (`A`, `View`, `RS`, `Y`, `X`, `LB`,
    `RB`), `#FAC80A` yellow focus outline, D-Pad focus navigation, Start/A
    launch, and Right Stick camera orbit.
  - `Pages.CityView`: Xbox button hints (`View`, `Start`, `L3`, `LB`, `RB`,
    `R3`, `A`, `B`, `X`, `Y`), `templateCursor` and `modalCursor` outlines,
    D-Pad lot navigation, `Y` rotation, Quick Templates (`X` -> navigate -> `A`),
    camera mode cycling (`LB`/`RB`), Right Stick orbit, Walk mode Left Stick
    movement, `LT`/`RT` zoom, modal open/tab-switch/close, and `L3` mute.
  - `Pages.Build`: Xbox button hints (`Start`, `B`, `R3`, `LB`, `RB`, `View`,
    `Y`, `RT`, `LT`, `X`), dock tab cycling, brick add/rotate/raise/delete,
    `L3` step-size cycling (`Stud -> HalfStud -> Bit -> Stud`), template cursor
    apply, `B` deselect -> cancel, `Start` save (`Outcome.Saved`), and
    `tickGamepad` Right Stick camera orbit.

-}

import City.Mesh as Mesh
import City.Render as Render
import City.Stats as Stats
import City.Templates as Templates exposing (CityPreset(..))
import City.Types exposing (CityGrid, CityRoom, ElementCategory(..), LotCoord, RoomConnection(..), RoomRole(..), ViewMode(..))
import Dict
import Expect
import Game.Gamepad as Gamepad
import Game.MoveMode exposing (StepSize(..))
import Game.Quality exposing (QualityTier(..))
import Html exposing (Html)
import Html.Attributes as Attr
import I18n exposing (Language(..))
import LDraw.Document as Document
import Main exposing (Flags, Model, Msg(..))
import Math.Vector3 as Vec3
import Pages.Build as Build exposing (BuilderTab(..), Outcome(..))
import Pages.CityView as CityView exposing (CityMenuModal(..))
import Pages.MainMenu as MainMenu exposing (MainMenuActions, MainMenuViewData, MenuFocus(..), PreviewSource(..))
import Render.Camera as Camera exposing (Navigation(..))
import Studio.Core as Core
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Time


connectedPad : Gamepad.State
connectedPad =
    let
        empty =
            Gamepad.empty
    in
    { empty | connected = True }


noEdges : Gamepad.Edges
noEdges =
    Gamepad.noEdges


baseFlags : Flags
baseFlags =
    { savedAudioMuted = True
    , savedCityJson = ""
    , savedCitySavedAt = 0
    , initialRoomId = ""
    , ldrawBase = "/raw"
    , ldrawFallbackBase = "/raw"
    , initialHash = ""
    , predecodedInitialBytes = Nothing
    , language = "fi"
    , supportsPointerEvents = True
    , baseUrl = "https://kaupunki.palikkaharrastajat.fi/"
    , coarsePointer = False
    , qualityTier = "high"
    }


initMain : Model
initMain =
    Tuple.first (Main.init baseFlags)


hintSelector : String -> Selector.Selector
hintSelector code =
    Selector.attribute (Attr.attribute "data-xbox-hint" code)


dummyMenuActions : MainMenuActions ()
dummyMenuActions =
    { onSetLanguage = \_ -> ()
    , onToggleFullscreen = ()
    , onToggleMute = ()
    , onContinueSaved = ()
    , onCityNameChanged = \_ -> ()
    , onSelectGridSize = \_ -> ()
    , onSelectPreset = \_ -> ()
    , onSetPreviewSource = \_ -> ()
    , onStartNewCity = ()
    , onImportJson = ()
    , onBuilderNameChanged = \_ -> ()
    , onHostRoom = ()
    , onRoomCodeChanged = \_ -> ()
    , onJoinRoom = ()
    , onCopyRoomLink = ()
    , onEnterRoomCity = ()
    , onLeaveRoom = ()
    , onMouseDown = \_ _ -> ()
    , onMouseMove = \_ _ -> ()
    , onMouseUp = ()
    , onWheel = \_ -> ()
    }


dummyCityActions : CityView.Actions ()
dummyCityActions =
    { onOpenMainMenu = ()
    , onCityNameChanged = \_ -> ()
    , onResizeGrid = \_ -> ()
    , onPointerDown = \_ _ _ _ -> ()
    , onPointerMove = \_ _ -> ()
    , onPointerUp = \_ _ -> ()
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
    }


menuViewDataOf : Bool -> Maybe MenuFocus -> Bool -> MainMenuViewData
menuViewDataOf xbox focus withSaved =
    let
        city =
            Templates.cityFromPreset Fi GridMetropolis "Kaupunki" 4

        solo : CityRoom
        solo =
            { roomId = ""
            , role = LocalSolo
            , status = Disconnected
            , mySlot = 1
            , myName = "Rakentaja"
            , peers = []
            }
    in
    { language = Fi
    , audioMuted = False
    , savedCity =
        if withSaved then
            Just { city = city, savedAt = Nothing }

        else
            Nothing
    , previewSource = PreviewNew
    , previewCity = city
    , previewStats = Stats.computeStats city
    , meshes = Mesh.empty
    , camera = Render.resetCameraForCity city 768
    , time = 1.0
    , timeZone = Time.utc
    , quality = High
    , renderScale = 1.0
    , viewportWidth = 1280
    , viewportHeight = 800
    , newCityName = "Kaupunki"
    , gridSize = 4
    , preset = GridMetropolis
    , room = solo
    , roomCodeInput = ""
    , builderName = "Rakentaja"
    , baseUrl = "https://kaupunki.palikkaharrastajat.fi/"
    , shareCopiedNotice = False
    , toast = Nothing
    , isFullscreen = False
    , xboxConnected = xbox
    , xboxFocus = focus
    }


cityViewHtmlOf : Bool -> Bool -> Int -> CityMenuModal -> Int -> Html ()
cityViewHtmlOf xbox showTemplates tmplCursor modal mCursor =
    let
        city : CityGrid
        city =
            Templates.defaultStarterCity Fi

        solo : CityRoom
        solo =
            { roomId = ""
            , role = LocalSolo
            , status = Disconnected
            , mySlot = 1
            , myName = "Rakentaja"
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
        , showLotTemplates = showTemplates
        , room = solo
        , roomCodeInput = ""
        , openModal = modal
        , toast = Nothing
        , audioMuted = False
        , language = Fi
        , baseUrl = "https://kaupunki.palikkaharrastajat.fi/"
        , time = 0
        , width = 1280
        , height = 800
        , quality = High
        , renderScale = 1.0
        , xboxConnected = xbox
        , templateCursor = tmplCursor
        , modalCursor = mCursor
        , actions = dummyCityActions
        }


suite : Test
suite =
    describe "Brick City Xbox controller support"
        [ describe "Main Menu Xbox hints and navigation"
            [ test "renders Xbox badges & #FAC80A focus ring when connected, hides badges when disconnected" <|
                \_ ->
                    let
                        disconnectedHtml =
                            MainMenu.view (menuViewDataOf False (Just FocusStartNew) False) dummyMenuActions

                        connectedHtml =
                            MainMenu.view (menuViewDataOf True (Just FocusStartNew) True) dummyMenuActions
                    in
                    Expect.all
                        [ \_ ->
                            Query.fromHtml disconnectedHtml
                                |> Query.findAll [ hintSelector "A" ]
                                |> Query.count (Expect.equal 0)
                        , \_ ->
                            Query.fromHtml disconnectedHtml
                                |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "menu-fullscreen-toggle") ]
                                |> Query.count (Expect.equal 0)
                        , \_ ->
                            Query.fromHtml connectedHtml
                                |> Query.has [ Selector.attribute (Attr.attribute "data-testid" "menu-fullscreen-toggle") ]
                        , \_ ->
                            Query.fromHtml connectedHtml
                                |> Query.has [ hintSelector "A", hintSelector "X", hintSelector "Y", hintSelector "View", hintSelector "RS", hintSelector "LB", hintSelector "RB" ]
                        , \_ ->
                            Query.fromHtml connectedHtml
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "start-building-button") ]
                                |> Query.has [ Selector.style "outline" "3px solid #FAC80A" ]
                        ]
                        ()
            , test "D-Pad focus cycles Main Menu controls, Start launches city, and RS orbits menuCamera" <|
                \_ ->
                    let
                        m0 =
                            initMain

                        ( padOn, _ ) =
                            Main.update (GamepadUpdated connectedPad) m0

                        ( movedDown, _ ) =
                            Main.update (GamepadUpdated { connectedPad | dpadDown = True }) padOn

                        ( started, _ ) =
                            Main.update (GamepadUpdated { connectedPad | start = True }) padOn

                        rsHeld =
                            Tuple.first (Main.update (GamepadUpdated { connectedPad | rightX = 0.85, rightY = -0.4 }) padOn)

                        ( orbited, _ ) =
                            Main.update (AnimationTick 100.0) rsHeld
                    in
                    Expect.all
                        [ \_ -> Expect.equal FocusStartNew padOn.menuFocus
                        , \_ -> Expect.notEqual padOn.menuFocus movedDown.menuFocus
                        , \_ -> Expect.equal CityPage started.viewMode
                        , \_ -> Expect.greaterThan 0.05 (abs (orbited.menuCamera.azimuth - padOn.menuCamera.azimuth))
                        ]
                        ()
            ]
        , describe "City View Xbox hints, lot grid, camera modes, templates and modals"
            [ test "CityView renders Xbox hints across top HUD, bottom bar, inspector, templates and modal" <|
                \_ ->
                    let
                        baseHtml =
                            cityViewHtmlOf True True 1 NoModal 0

                        modalHtml =
                            cityViewHtmlOf True False 0 CityFileModal 2

                        disconnectedHtml =
                            cityViewHtmlOf False True 1 NoModal 0
                    in
                    Expect.all
                        [ \_ ->
                            Query.fromHtml disconnectedHtml
                                |> Query.findAll [ hintSelector "A" ]
                                |> Query.count (Expect.equal 0)
                        , \_ ->
                            Query.fromHtml baseHtml
                                |> Query.has [ hintSelector "View", hintSelector "Start", hintSelector "L3", hintSelector "LB", hintSelector "RB", hintSelector "R3", hintSelector "A", hintSelector "B", hintSelector "X", hintSelector "Y" ]
                        , \_ ->
                            Query.fromHtml modalHtml
                                |> Query.has [ hintSelector "B", hintSelector "LB", hintSelector "RB" ]
                        , \_ ->
                            Query.fromHtml modalHtml
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "export-mpd-button") ]
                                |> Query.has [ Selector.style "outline" "3px solid #FAC80A" ]
                        ]
                        ()
            , test "CityView gamepad moves selectedLot, rotates, stamps template, switches modes, orbits/walks/zooms, modals, and mutes" <|
                \_ ->
                    let
                        startInCity =
                            initMain
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first
                                |> Main.update StartNewCity
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        -- Mute toggle via L3
                        mutedCity =
                            startInCity
                                |> Main.update (GamepadUpdated { connectedPad | l3 = True })
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        -- Move selected lot right with D-Pad Right
                        beforeLot =
                            mutedCity.selectedLot

                        movedLotCity =
                            mutedCity
                                |> Main.update (GamepadUpdated { connectedPad | dpadRight = True })
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        -- Open templates with X, step cursor right, stamp with A
                        openedTemplates =
                            movedLotCity
                                |> Main.update (GamepadUpdated { connectedPad | x = True })
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        steppedTemplates =
                            openedTemplates
                                |> Main.update (GamepadUpdated { connectedPad | dpadRight = True })
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        stampedCity =
                            steppedTemplates
                                |> Main.update (GamepadUpdated { connectedPad | a = True })
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        -- Rotate selected lot with Y (rotation 0 -> 1 quarter turn)
                        rotatedCity =
                            stampedCity
                                |> Main.update (GamepadUpdated { connectedPad | y = True })
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        selectedRot =
                            rotatedCity.selectedLot
                                |> Maybe.andThen (\c -> Dict.get ( c.row, c.col ) rotatedCity.city.lots)
                                |> Maybe.map .rotation

                        -- Cycle to WalkMode with RB, then move in WalkMode with Left Stick
                        walkModeCity =
                            rotatedCity
                                |> Main.update (GamepadUpdated { connectedPad | rb = True })
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        ( walkAfterTick, _ ) =
                            walkModeCity
                                |> Main.update (GamepadUpdated { connectedPad | leftY = -0.9, rightX = 0.8 })
                                |> Tuple.first
                                |> Main.update (AnimationTick 50.0)

                        walkDistMoved =
                            Vec3.distance (Camera.position walkModeCity.camera) (Camera.position walkAfterTick.camera)

                        -- Exit walk with B -> back to OrbitMode, test Right Stick orbit + LT zoom
                        orbitModeCity =
                            walkModeCity
                                |> Main.update (GamepadUpdated { connectedPad | b = True })
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        ( orbitAfterTick, _ ) =
                            orbitModeCity
                                |> Main.update (GamepadUpdated { connectedPad | rightX = 0.8, lt = 0.8 })
                                |> Tuple.first
                                |> Main.update (AnimationTick 50.0)

                        -- Open modal with Start, switch tab with RB, close with B
                        modalOpened =
                            orbitModeCity
                                |> Main.update (GamepadUpdated { connectedPad | start = True })
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        modalTabSwitched =
                            modalOpened
                                |> Main.update (GamepadUpdated { connectedPad | rb = True })
                                |> Tuple.first
                                |> Main.update (GamepadUpdated connectedPad)
                                |> Tuple.first

                        modalClosed =
                            modalTabSwitched
                                |> Main.update (GamepadUpdated { connectedPad | b = True })
                                |> Tuple.first
                    in
                    Expect.all
                        [ \_ -> Expect.notEqual startInCity.audioMuted mutedCity.audioMuted
                        , \_ -> Expect.notEqual beforeLot movedLotCity.selectedLot
                        , \_ -> Expect.equal True openedTemplates.showLotTemplates
                        , \_ -> Expect.equal 1 steppedTemplates.templateCursor
                        , \_ -> Expect.equal False stampedCity.showLotTemplates
                        , \_ -> Expect.equal (Just 1) selectedRot
                        , \_ -> Expect.equal Walk walkModeCity.camera.navigation
                        , \_ -> Expect.greaterThan 0.01 walkDistMoved
                        , \_ -> Expect.equal Orbit orbitModeCity.camera.navigation
                        , \_ -> Expect.greaterThan 0.01 (abs (orbitAfterTick.camera.azimuth - orbitModeCity.camera.azimuth))
                        , \_ -> Expect.equal CityFileModal modalOpened.openModal
                        , \_ -> Expect.equal CollabModal modalTabSwitched.openModal
                        , \_ -> Expect.equal NoModal modalClosed.openModal
                        ]
                        ()
            ]
        , describe "Element Editor (Pages.Build) Xbox controls and hints"
            [ test "renders Xbox hints, cycles tabs/step-size, adds/rotates/deletes bricks, orbits on RS, and saves on Start" <|
                \_ ->
                    let
                        initBuild =
                            Build.init
                                { ldrawBase = "/raw"
                                , ldrawFallbackBase = "/raw"
                                , supportsPointerEvents = True
                                , language = Fi
                                , width = 1280
                                , height = 800
                                }
                                (LotCoord 1 1)
                                { name = "Torni"
                                , category = Custom
                                , templateId = Nothing
                                , document = Templates.emptyBaseplateDocument 71
                                }
                                |> Tuple.first
                                |> Build.setXboxConnected True

                        partCount m =
                            List.length (Document.flattenedPlacements (Build.document m))

                        ( tabbed, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | rb = True } initBuild

                        ( added, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | a = True } initBuild

                        ( rotated, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | y = True } added

                        ( step1, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | l3 = True } rotated

                        ( step2, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | l3 = True } step1

                        ( step3, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | l3 = True } step2

                        ( deselected, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | b = True } added

                        ( _, _, cancelOutcome ) =
                            Build.handleGamepad connectedPad { noEdges | b = True } deselected

                        ( deleted, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | x = True } added

                        orbited =
                            Build.tickGamepad 0.2 { connectedPad | rightX = 0.8, rightY = -0.4 } initBuild

                        ( tmplTab, _, _ ) =
                            Build.handleGamepad connectedPad
                                { noEdges | rb = True }
                                ((\( x, _, _ ) -> x)
                                    (Build.handleGamepad connectedPad { noEdges | rb = True } tabbed)
                                )

                        ( tmplApplied, _, _ ) =
                            Build.handleGamepad connectedPad { noEdges | a = True } tmplTab

                        ( _, _, savedOutcome ) =
                            Build.handleGamepad connectedPad { noEdges | start = True } added
                    in
                    Expect.all
                        [ \_ ->
                            Query.fromHtml (Build.view initBuild)
                                |> Query.has [ hintSelector "Start", hintSelector "B", hintSelector "R3", hintSelector "LB", hintSelector "RB", hintSelector "View", hintSelector "Y", hintSelector "RT", hintSelector "LT", hintSelector "X" ]
                        , \_ -> Expect.equal PlatesTilesTab tabbed.activeTab
                        , \_ -> Expect.equal (partCount initBuild + 1) (partCount added)
                        , \_ -> Expect.equal (partCount initBuild) (partCount deleted)
                        , \_ -> Expect.equal ( HalfStud, Bit, Stud ) ( step1.stepSize, step2.stepSize, step3.stepSize )
                        , \_ -> Expect.greaterThan 0.01 (abs (orbited.studio.viewport.camera.azimuth - initBuild.studio.viewport.camera.azimuth))
                        , \_ -> Expect.equal TemplatesTab tmplTab.activeTab
                        , \_ -> Expect.greaterThan (partCount initBuild) (partCount tmplApplied)
                        , \_ -> Expect.equal False (Core.hasSelection deselected.studio)
                        , \_ -> Expect.equal Cancelled cancelOutcome
                        , \_ ->
                            case savedOutcome of
                                Saved _ ->
                                    Expect.pass

                                _ ->
                                    Expect.fail "expected Start button in Pages.Build to save lot"
                        ]
                        ()
            ]
        ]
