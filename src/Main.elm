module Main exposing (Flags, Model, Msg(..), init, isBuildRouteHash, isCityRouteHash, isMenuHash, main, update)

{-| Top-level Elm Architecture entry point for Brick City (`brick-city`).
Deployed to <https://kaupunki.palikkaharrastajat.fi/>.

Orchestrates:

  - Three top-level pages: Main Menu / New Game (`Pages.MainMenu`), the
    interactive 3D City View (`Pages.CityView`), and the 3D 8x8 Element Editor
    (`Pages.Build` built on `Studio.Core`).
  - Automatic `localStorage` persistence of the player's city (with saved
    timestamp), JSON export/import, and full multi-submodel `.mpd` export of the
    combined city.
  - Real-time collaborative city building over Cloudflare signaling rooms
    (`#/city/:roomId`) via `city-sync.js`.
  - LDraw part fetching & caching (`Game.PartLoading`) plus GPU mesh compilation
    (`City.Mesh`).
  - Adaptive graphics quality (`Game.Quality` tiers and the `Game.FrameGuard`
    render scale) for the city and main-menu canvases, stepped down on
    sustained slow frames or memory pressure (`quality-monitor.js`).

-}

import Browser
import Browser.Events
import City.Bounds as Bounds
import City.I18n as CityI18n
import City.Ingest as Ingest
import City.Mesh as Mesh exposing (MeshCache)
import City.Persistence as Persistence exposing (RoomUpdate(..))
import City.Render as Render
import City.Sim as Sim
import City.Stats as Stats
import City.Templates as Templates exposing (CityPreset(..), Template)
import City.Types exposing (CityGrid, CityRoom, GameMode(..), LotCoord, LotElement, RoomConnection(..), RoomRole(..), SimOverlay(..), SimRules, SimSpeed, ViewMode(..), hashLdrawText)
import Dict exposing (Dict)
import EmbeddedParts
import Game.FrameGuard as FrameGuard exposing (FrameGuard)
import Game.Gamepad as Gamepad
import Game.PartLoading as PartLoading
import Game.Ports as GamePorts
import Game.Quality as Quality exposing (QualityMode(..), QualityTier)
import Game.Snapshot as GameSnapshot
import Html exposing (Html, div)
import Html.Attributes as Attr
import Http
import I18n exposing (Language(..))
import Json.Decode as Decode
import Json.Encode as Encode
import LDraw.Document as Document exposing (Document)
import LDraw.Parser as Parser
import LDraw.Resolve as Resolve exposing (PartCache, ResolverConfig)
import LDraw.Writer as Writer
import Math.Vector3 exposing (vec3)
import Pages.Build as Build
import Pages.CityView as CityView exposing (CityMenuModal(..))
import Pages.MainMenu as MainMenu exposing (MenuFocus(..), PreviewSource(..), SavedCitySummary)
import Ports
import Render.Camera as Camera exposing (Camera, Navigation(..))
import Studio.Snapshot as Snapshot
import Task
import Time
import UI.CameraGlobe as CameraGlobe
import Viewport.Navigation as Navigation


{-| Startup flags passed from `main.js`.
-}
type alias Flags =
    { savedAudioMuted : Bool
    , savedCityJson : String
    , savedCitySavedAt : Float
    , initialRoomId : String
    , ldrawBase : String
    , ldrawFallbackBase : String
    , initialHash : String
    , predecodedInitialBytes : Maybe (List Int)
    , language : String
    , supportsPointerEvents : Bool
    , baseUrl : String
    , coarsePointer : Bool
    , qualityMode : String
    , qualityTier : String
    , devicePixelRatio : Float
    , safeMode : Bool
    }


type CanvasDrag
    = NoCanvasDrag
    | Orbiting { startX : Float, startY : Float, travel : Float, pan : Bool }
    | Pinching Pinch


{-| Two fingers on the city canvas: how far apart they are and their midpoint,
as of the last move. Spreading them zooms in (`Viewport.Navigation.applyPinchZoom`,
so walk mode walks instead), moving both pans.
-}
type alias Pinch =
    { distance : Float
    , midX : Float
    , midY : Float
    }


{-| Top-level application state.
-}
type alias Model =
    { resolver : ResolverConfig
    , partCache : PartCache
    , meshes : MeshCache
    , city : CityGrid
    , savedCity : Maybe SavedCitySummary
    , camera : Camera
    , selectedLot : Maybe LotCoord
    , hoveredLot : Maybe LotCoord
    , clipboard : Maybe LotElement
    , showLotTemplates : Bool
    , canvasDrag : CanvasDrag
    , canvasPointers : Dict Int ( Float, Float )
    , globeDrag : Maybe CameraGlobe.Drag
    , heldKeys : { w : Bool, a : Bool, s : Bool, d : Bool }
    , viewMode : ViewMode
    , builder : Maybe Build.Model
    , menuCityName : String
    , menuCityNameEdited : Bool
    , menuGridSize : Int
    , menuPreset : CityPreset
    , menuPreviewSource : PreviewSource
    , menuPreviewCity : CityGrid
    , menuCamera : Camera
    , menuDragging : Bool
    , timeZone : Time.Zone
    , shareCopiedTimer : Float
    , room : CityRoom
    , roomCodeInput : String
    , openModal : CityMenuModal
    , toast : Maybe ( String, Float )
    , audioMuted : Bool
    , language : Language
    , time : Float
    , timestampCounter : Int
    , viewportWidth : Int
    , viewportHeight : Int
    , ldrawBase : String
    , ldrawFallbackBase : String
    , supportsPointerEvents : Bool
    , baseUrl : String
    , gamepad : Gamepad.Pad
    , isFullscreen : Bool
    , menuFocus : MenuFocus
    , templateCursor : Int
    , modalCursor : Int
    , coarsePointer : Bool
    , safeMode : Bool
    , qualityMode : QualityMode
    , quality : Maybe QualityTier
    , devicePixelRatio : Float
    , frameGuard : FrameGuard
    , frameMonitor : Quality.FrameMonitor
    , settleSeconds : Float
    , partsPending : Bool
    , menuSimMode : Bool
    , menuSimRules : SimRules
    , simOverlay : SimOverlay
    , simMenuOpen : Bool
    , simCarry : Float
    , snapshot : Snapshot.Model
    }


{-| Top-level application messages.
-}
type Msg
    = PartFetched String (Result Http.Error String)
    | ViewportResized { width : Int, height : Int }
    | AnimationTick Float
    | GotTimeZone Time.Zone
    | GotSavedTimestamp Time.Posix
    | HashChanged String
    | KeyDown String
    | KeyUp String
    | MenuCityNameChanged String
    | MenuPickGridSize Int
    | MenuPickPreset CityPreset
    | MenuSetPreviewSource PreviewSource
    | MenuCanvasMouseDown Float Float
    | MenuCanvasMouseMove Float Float
    | MenuCanvasMouseUp
    | MenuCanvasWheel Float
    | ContinueSavedCity
    | StartNewCity
    | MenuSetSimMode Bool
    | MenuSetSimRules SimRules
    | SetSimSpeed SimSpeed
    | CycleSimOverlay
    | ToggleSimMenu
    | TakeSimLoan
    | ReturnToMainMenu
    | MenuHostRoom
    | EnterRoomCity
    | BuilderNameChanged String
    | SetLanguage Language
    | CityNameChanged String
    | ResizeGrid Int
    | CanvasPointerDown Int Float Float Int Bool
    | CanvasPointerMove Int Float Float
    | CanvasPointerUp Int Float Float
    | CanvasPointerCancel Int
    | CanvasDoubleClick Float Float
    | CanvasWheel Float
    | GlobePress ( Float, Float )
    | GlobeMove ( Float, Float )
    | GlobeRelease
    | GlobeZoom Float
    | GlobeZoomDone
    | GlobeReset
    | SetCameraMode CityView.CameraMode
    | EditSelectedLot
    | RotateSelectedLot
    | CopySelectedLot
    | PasteSelectedLot
    | ClearSelectedLot
    | StampTemplate Template
    | ToggleLotTemplates
    | DeselectLot
    | CityViewNoOp
    | ToggleModal CityMenuModal
    | HostRoom
    | JoinRoom
    | LeaveRoom
    | RoomCodeInput String
    | CopyRoomLink
    | RoomStateChanged Decode.Value
    | RemoteSnapshotReceived Decode.Value
    | RemoteLotUpdated Decode.Value
    | RoomError String
    | LoadStarterCity
    | NewEmptyCity
    | ExportMpd
    | ExportJson
    | RequestImportJson
    | JsonImported String
    | ToggleLanguage
    | ToggleFullscreen
    | FullscreenChanged Bool
    | ToggleMute
    | BuildMsg Build.Msg
    | QrCodeScanned String
    | QrScannerError String
    | GamepadUpdated Gamepad.State
    | QualityLoaded String
    | QualityModeLoaded String
    | CycleQualityMode
    | QualityStepDown String
    | OpenCitySnapshot
    | CitySnapshotMsg Snapshot.Msg


{-| Elm program entry point.
-}
main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        }


{-| Return `True` when a URL hash explicitly targets the Main Menu (`""`, `"#"`,
`"#/"`, `"#menu"`, `"#/menu"`, or language-only hashes).
-}
isMenuHash : String -> Bool
isMenuHash rawHash =
    let
        clean =
            String.toLower (String.trim rawHash)
    in
    List.member clean [ "", "#", "#/", "#menu", "#/menu" ]
        || String.startsWith "#lang=" clean
        || String.startsWith "#/lang=" clean


{-| Return `True` when a URL hash targets the solo City View (`"#/city"`, `"#city"`,
`"#/play"`, or `"#play"` without a collaborative room suffix).
-}
isCityRouteHash : String -> Bool
isCityRouteHash rawHash =
    let
        clean =
            String.toLower (String.trim rawHash)
    in
    List.member clean [ "#city", "#/city", "#play", "#/play" ]


{-| Return `True` when a URL hash asks to open directly into the 8x8 Element Editor (`#build` or `#build&b/...`).
-}
isBuildRouteHash : String -> Bool
isBuildRouteHash rawHash =
    let
        trimmed : String
        trimmed =
            String.trim rawHash

        fragment : String
        fragment =
            if String.startsWith "#" trimmed then
                String.dropLeft 1 trimmed

            else
                trimmed
    in
    String.split "&" fragment
        |> List.any (\seg -> String.toLower (String.trim seg) == "build")


{-| Initialize application state from startup flags.
-}
init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        lang =
            CityI18n.fromFlag flags.language

        decodedSaved =
            if not (String.isEmpty (String.trim flags.savedCityJson)) then
                case Persistence.decodeCityJson flags.savedCityJson of
                    Ok loaded ->
                        let
                            savedPosix =
                                if flags.savedCitySavedAt > 0 then
                                    Just (Time.millisToPosix (round flags.savedCitySavedAt))

                                else
                                    Nothing
                        in
                        Just { city = loaded, savedAt = savedPosix }

                    Err _ ->
                        Nothing

            else
                Nothing

        defaultMenuName =
            CityI18n.defaultCityName lang

        defaultPreviewCity =
            Templates.cityFromPreset lang GridMetropolis defaultMenuName 4

        activeCity =
            case decodedSaved of
                Just saved ->
                    saved.city

                Nothing ->
                    Templates.defaultStarterCity lang

        hasRoomLink =
            not (String.isEmpty (String.trim flags.initialRoomId))

        initialViewMode =
            if hasRoomLink then
                CityPage

            else if isCityRouteHash flags.initialHash && decodedSaved /= Nothing then
                CityPage

            else
                MainMenuPage

        initialPreviewSource =
            case decodedSaved of
                Just _ ->
                    PreviewSaved

                Nothing ->
                    PreviewNew

        initialPreview =
            case initialPreviewSource of
                PreviewSaved ->
                    activeCity

                PreviewNew ->
                    defaultPreviewCity

        initialRoom =
            { roomId = flags.initialRoomId
            , role =
                if String.isEmpty flags.initialRoomId then
                    LocalSolo

                else
                    RoomGuest
            , status =
                if String.isEmpty flags.initialRoomId then
                    Disconnected

                else
                    Connecting
            , mySlot = 1
            , myName = "Rakentaja"
            , peers = []
            }

        baseModel =
            { resolver = PartLoading.resolverFromFlags flags
            , partCache = EmbeddedParts.cache
            , meshes = Mesh.empty
            , city = activeCity
            , savedCity = decodedSaved
            , camera = Render.resetCameraForCity activeCity 768
            , selectedLot =
                -- On a touch screen the city opens with no lot card over it.
                if flags.coarsePointer then
                    Nothing

                else
                    Just (LotCoord 1 1)
            , hoveredLot = Nothing
            , clipboard = Nothing
            , showLotTemplates = False
            , canvasDrag = NoCanvasDrag
            , canvasPointers = Dict.empty
            , globeDrag = Nothing
            , heldKeys = { w = False, a = False, s = False, d = False }
            , viewMode = initialViewMode
            , builder = Nothing
            , menuCityName = defaultMenuName
            , menuCityNameEdited = False
            , menuGridSize = 4
            , menuPreset = GridMetropolis
            , menuPreviewSource = initialPreviewSource
            , menuPreviewCity = defaultPreviewCity
            , menuCamera = Render.resetCameraForCity initialPreview 768
            , menuDragging = False
            , timeZone = Time.utc
            , shareCopiedTimer = 0
            , room = initialRoom
            , roomCodeInput = flags.initialRoomId
            , openModal = NoModal
            , toast = Nothing
            , audioMuted = flags.savedAudioMuted
            , language = lang
            , time = 0
            , timestampCounter = 100
            , viewportWidth = 1024
            , viewportHeight = 768
            , ldrawBase = flags.ldrawBase
            , ldrawFallbackBase = flags.ldrawFallbackBase
            , supportsPointerEvents = flags.supportsPointerEvents
            , baseUrl = flags.baseUrl
            , gamepad = Gamepad.init
            , isFullscreen = False
            , menuFocus =
                if decodedSaved /= Nothing then
                    FocusContinue

                else
                    FocusStartNew
            , templateCursor = 0
            , modalCursor = 0
            , coarsePointer = flags.coarsePointer
            , safeMode = flags.safeMode
            , qualityMode = initialQualityMode
            , quality = Quality.fromString flags.qualityTier
            , devicePixelRatio = clamp 1.0 2.0 flags.devicePixelRatio
            , frameGuard = FrameGuard.limit (Quality.renderScaleCeiling initialQuality) FrameGuard.init
            , frameMonitor = Quality.initMonitor
            , settleSeconds = 0
            , partsPending = False
            , menuSimMode = False
            , menuSimRules = Sim.defaultRules
            , simOverlay = NoOverlay
            , simMenuOpen = False
            , simCarry = 0
            , snapshot = Snapshot.init
            }

        initialQualityMode =
            Quality.modeFromString flags.qualityMode
                |> Maybe.withDefault Auto

        initialQuality =
            Quality.resolveTier
                { safeMode = flags.safeMode
                , isMobile = flags.coarsePointer
                , mode = initialQualityMode
                , autoTier = Quality.fromString flags.qualityTier
                }

        hasIncomingPayload : Bool
        hasIncomingPayload =
            flags.predecodedInitialBytes
                /= Nothing
                || String.contains "b/" flags.initialHash
                || String.contains "model=" flags.initialHash

        decodedIncoming : Maybe ( Ingest.DecodedElement, { heightPlates : Int, partCount : Int } )
        decodedIncoming =
            if hasIncomingPayload then
                case Ingest.decodeElementInput flags.predecodedInitialBytes flags.initialHash of
                    Ok decoded ->
                        case Ingest.validateElement decoded.document of
                            Ok metrics ->
                                Just ( decoded, metrics )

                            Err _ ->
                                Nothing

                    Err _ ->
                        Nothing

            else
                Nothing

        isBuildRoute : Bool
        isBuildRoute =
            isBuildRouteHash flags.initialHash

        ( refreshed, fetchCmd ) =
            refreshCityMeshes baseModel
    in
    if isBuildRoute then
        let
            ( title, doc ) =
                case decodedIncoming of
                    Just ( decoded, _ ) ->
                        ( decoded.title, decoded.document )

                    Nothing ->
                        ( CityI18n.lotLabel lang 0 0, Templates.emptyBaseplateDocument 71 )

            ( editorModel, editorCmd ) =
                openEditorWithDocument (LotCoord 0 0) title doc refreshed
        in
        ( editorModel
        , Cmd.batch [ fetchCmd, editorCmd, Task.perform GotTimeZone Time.here ]
        )

    else if not hasRoomLink then
        case decodedIncoming of
            Just ( decoded, metrics ) ->
                let
                    ldrawStr : String
                    ldrawStr =
                        Writer.writeDocument decoded.document

                    importedEl : LotElement
                    importedEl =
                        { id = "carried-lot"
                        , name = decoded.title
                        , category = Stats.inferCategory decoded.document metrics.heightPlates
                        , ldrawText = ldrawStr
                        , document = decoded.document
                        , contentHash = hashLdrawText ldrawStr
                        , templateId = Nothing
                        , rotation = 0
                        , updatedAt = 1
                        , updatedBy = "Rakentaja"
                        , partCount = metrics.partCount
                        , heightPlates = metrics.heightPlates
                        }

                    toastText : String
                    toastText =
                        case lang of
                            Fi ->
                                "Kannossa ollut rakennelma valmiina — valitse tontti ja Liitä!"

                            En ->
                                "Carried build ready — pick a lot and Paste!"

                    ( importedModel, importedFetchCmd ) =
                        refreshCityMeshes
                            { refreshed
                                | viewMode = CityPage
                                , clipboard = Just importedEl
                                , toast = Just ( toastText, 5.0 )
                            }
                in
                ( importedModel
                , Cmd.batch [ fetchCmd, importedFetchCmd, Task.perform GotTimeZone Time.here ]
                )

            Nothing ->
                ( refreshed
                , Cmd.batch [ fetchCmd, Task.perform GotTimeZone Time.here ]
                )

    else
        ( refreshed
        , Cmd.batch [ fetchCmd, Task.perform GotTimeZone Time.here ]
        )


{-| The quality tier in effect: respects an explicit `Fixed` mode (bypassing
the mobile cap), uses the detected/stepped tier in `Auto` mode, and always
uses `Low` in safe mode after a crash (`Quality.resolveTier`).
-}
effectiveQuality : Model -> QualityTier
effectiveQuality model =
    Quality.resolveTier
        { safeMode = model.safeMode
        , isMobile = model.coarsePointer
        , mode = model.qualityMode
        , autoTier = model.quality
        }


{-| Canvas render scale (per side) chosen by the `Game.FrameGuard`.
-}
renderScaleOf : Model -> Float
renderScaleOf model =
    toFloat (FrameGuard.scaled model.frameGuard 1000) / 1000


{-| Seconds after a mesh refresh or a page switch during which frames are
not measured: lot compilation, part parsing and GPU uploads hitch for a
moment, which says nothing about the device's steady-state cost.
-}
meshSettleSeconds : Float
meshSettleSeconds =
    2.0


{-| Start (or restart) the settle window and forget hitches counted so far.
-}
startSettle : Model -> Model
startSettle model =
    { model | settleSeconds = meshSettleSeconds, frameMonitor = Quality.initMonitor }


{-| Whether any catalog part is still being fetched.
-}
hasPendingParts : PartCache -> Bool
hasPendingParts cache =
    Dict.foldl
        (\_ status acc ->
            acc
                || (case status of
                        Resolve.Loading ->
                            True

                        _ ->
                            False
                   )
        )
        False
        cache


{-| Feed one raw animation frame (`dtMs`, unclamped) to the frame guard and
the quality monitor. Only frames of the city and main-menu canvases count,
and only while no modal covers them: the lot editor (`Pages.Build`) has its
own canvas, and a modal-covered or idle view says nothing about the city's
cost. Frames are also skipped while parts are still loading and during the
settle window after a mesh refresh or page switch (`startSettle`), so loading
hitches never step the tier down. A proactive step-down lowers the tier, caps
the render scale and tells `quality-monitor.js` to remember the tier.
-}
recordCanvasFrame : Float -> Model -> ( Model, Cmd Msg )
recordCanvasFrame dtMs model =
    let
        canvasVisible : Bool
        canvasVisible =
            (model.viewMode == CityPage || model.viewMode == MainMenuPage) && model.openModal == NoModal
    in
    if not canvasVisible || not (Quality.isAdaptive model.qualityMode) || model.safeMode then
        ( model, Cmd.none )

    else if model.partsPending then
        ( startSettle model, Cmd.none )

    else if model.settleSeconds > 0 then
        ( { model | settleSeconds = max 0 (model.settleSeconds - dtMs / 1000) }, Cmd.none )

    else
        let
            nextGuard : FrameGuard
            nextGuard =
                FrameGuard.record dtMs model.frameGuard

            renderScale : Float
            renderScale =
                toFloat (FrameGuard.scaled nextGuard 1000) / 1000

            ( nextMonitor, shouldStepDown ) =
                Quality.recordFrame dtMs renderScale model.frameMonitor

            currentTier : QualityTier
            currentTier =
                effectiveQuality model

            nextTier : QualityTier
            nextTier =
                Quality.stepDown currentTier
        in
        if shouldStepDown && nextTier /= currentTier then
            ( { model
                | quality = Just nextTier
                , frameGuard = FrameGuard.limit (Quality.renderScaleCeiling nextTier) nextGuard
                , frameMonitor = nextMonitor
              }
            , GamePorts.qualityTierChanged (Quality.toString nextTier)
            )

        else
            ( { model | frameGuard = nextGuard, frameMonitor = nextMonitor }, Cmd.none )


displayedMenuCity : Model -> CityGrid
displayedMenuCity model =
    case ( model.menuPreviewSource, model.savedCity ) of
        ( PreviewSaved, Just saved ) ->
            saved.city

        _ ->
            model.menuPreviewCity


activeSceneCity : Model -> CityGrid
activeSceneCity model =
    case model.viewMode of
        MainMenuPage ->
            displayedMenuCity model

        _ ->
            model.city


refreshCityMeshes : Model -> ( Model, Cmd Msg )
refreshCityMeshes model =
    let
        res =
            Mesh.refreshMeshes (activeSceneCity model) model.partCache model.meshes
    in
    ( startSettle { model | meshes = res.meshes, partCache = res.cache, partsPending = hasPendingParts res.cache }
    , PartLoading.fetchParts model.resolver PartFetched res.fetch
    )


{-| Attach a warning toast if a modification is performed while in an active room session that is not connected.
-}
warnIfOfflineRoom : Model -> Model
warnIfOfflineRoom model =
    if model.room.role /= LocalSolo && model.room.status /= Connected then
        { model | toast = Just ( CityI18n.offlineSaveNotice model.language, 4.0 ) }

    else
        model


persistLocalCity : Model -> ( Model, Cmd Msg )
persistLocalCity model =
    let
        existingSavedAt =
            model.savedCity |> Maybe.andThen .savedAt

        updated =
            { model | savedCity = Just { city = model.city, savedAt = existingSavedAt } }
    in
    ( updated
    , Cmd.batch
        [ Ports.saveCity (Persistence.encodeCityJson model.city)
        , Task.perform GotSavedTimestamp Time.now
        ]
    )


sfxCmd : String -> Cmd Msg
sfxCmd kind =
    Ports.playSfx (Encode.object [ ( "type", Encode.string kind ) ])


{-| Top-level application update function. A page switch restarts the
frame-measurement settle window (`startSettle`).
-}
update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        ( next, cmd ) =
            case simGuard msg model of
                Just refused ->
                    refused

                Nothing ->
                    updatePage msg model
    in
    if next.viewMode /= model.viewMode then
        ( startSettle next, cmd )

    else
        ( next, cmd )


{-| Refuse actions a Sim city doesn't allow: resizing beyond milestone unlocks,
or guests overriding the host's clock or loan.
-}
simGuard : Msg -> Model -> Maybe ( Model, Cmd Msg )
simGuard msg model =
    let
        refuse text =
            Just ( { model | openModal = NoModal, toast = Just ( text model.language, 5.0 ) }, sfxCmd "error" )
    in
    case msg of
        ResizeGrid size ->
            case Sim.simState model.city of
                Just state ->
                    let
                        clamped =
                            Bounds.clampGridSize size

                        canExpand =
                            state.rules.milestones
                                && model.room.role
                                /= RoomGuest
                                && clamped
                                > model.city.cols
                                && clamped
                                <= Sim.maxUnlockedGridSize state
                    in
                    if clamped /= model.city.cols && not canExpand then
                        refuse CityI18n.simNoResizeNotice

                    else
                        Nothing

                Nothing ->
                    Nothing

        SetSimSpeed _ ->
            if Sim.isSim model.city && model.room.role == RoomGuest then
                Just ( { model | toast = Just ( CityI18n.simHostControlsClockLabel model.language, 3.0 ) }, Cmd.none )

            else
                Nothing

        TakeSimLoan ->
            if Sim.isSim model.city && model.room.role == RoomGuest then
                Just ( { model | toast = Just ( CityI18n.simHostControlsClockLabel model.language, 3.0 ) }, Cmd.none )

            else
                Nothing

        MenuPickGridSize size ->
            if model.menuSimMode && Bounds.clampGridSize size /= Sim.config.simGridSize then
                Just ( model, Cmd.none )

            else
                Nothing

        _ ->
            Nothing


{-| Build the new city configured on the main menu (Sandbox or Sim with opt-in rules).
-}
configuredNewCity : Model -> CityGrid
configuredNewCity model =
    if model.menuSimMode then
        Templates.cityFromPreset model.language model.menuPreset model.menuCityName Sim.config.simGridSize
            |> (\c -> { c | mode = Sim (Sim.newStateWithRules model.menuSimRules) })

    else
        Templates.cityFromPreset model.language model.menuPreset model.menuCityName model.menuGridSize


{-| Run a Sim city's clock while its city view is in front: not in the
editor, the menu or an open dialog, and not as a room guest (host is
authoritative). Saves every few months and broadcasts ticks in hosted rooms.
-}
tickSim : Float -> Model -> ( Model, Cmd Msg )
tickSim dt model =
    case model.city.mode of
        Sim state ->
            if model.room.role == RoomGuest then
                ( model, Cmd.none )

            else if model.viewMode == CityPage && model.openModal == NoModal then
                let
                    ran =
                        Sim.runClock dt model.simCarry model.city state

                    oldCity =
                        model.city

                    newMilestones =
                        Sim.newlyReachedMilestones state ran.state

                    unlockedSize =
                        Sim.maxUnlockedGridSize ran.state

                    grewGrid =
                        unlockedSize > oldCity.cols

                    nextCity =
                        { oldCity
                            | mode = Sim ran.state
                            , cols =
                                if grewGrid then
                                    unlockedSize

                                else
                                    oldCity.cols
                            , rows =
                                if grewGrid then
                                    unlockedSize

                                else
                                    oldCity.rows
                            , version =
                                if grewGrid then
                                    oldCity.version + 1

                                else
                                    oldCity.version
                        }

                    justBankrupt =
                        not state.bankrupt && ran.state.bankrupt

                    nextToast =
                        case List.reverse newMilestones of
                            m :: _ ->
                                Just ( CityI18n.simMilestoneToast model.language m.residents m.bonus m.unlockGridSize, 6.0 )

                            [] ->
                                model.toast

                    ticked =
                        { model
                            | simCarry = ran.carry
                            , city = nextCity
                            , toast = nextToast
                        }

                    milestoneSfx =
                        if not (List.isEmpty newMilestones) then
                            sfxCmd "join"

                        else if justBankrupt then
                            sfxCmd "error"

                        else
                            Cmd.none

                    ( afterMesh, meshCmd ) =
                        if grewGrid then
                            refreshCityMeshes ticked

                        else
                            ( ticked, Cmd.none )

                    ( persisted, saveCmd ) =
                        if ran.months > 0 && (modBy 3 ran.state.month < ran.months || not (List.isEmpty newMilestones) || justBankrupt) then
                            persistLocalCity afterMesh

                        else
                            ( afterMesh, Cmd.none )

                    syncCmd =
                        if model.room.role == RoomHost && ran.months > 0 then
                            Ports.sendCitySnapshot (Persistence.encodeCityValue persisted.city)

                        else
                            Cmd.none
                in
                ( persisted, Cmd.batch [ meshCmd, saveCmd, syncCmd, milestoneSfx ] )

            else
                ( model, Cmd.none )

        Sandbox ->
            ( model, Cmd.none )


{-| City statistics; in a Sim city the population is its actual residents.
-}
cityStats : CityGrid -> City.Types.CityStats
cityStats city =
    let
        stats =
            Stats.computeStats city
    in
    case Sim.simState city of
        Just state ->
            { stats | population = Sim.population city state }

        Nothing ->
            stats


{-| Money left for building, if the city is a Sim city.
-}
simBudget : Model -> Maybe Int
simBudget model =
    Sim.simState model.city |> Maybe.map .funds


updatePage : Msg -> Model -> ( Model, Cmd Msg )
updatePage msg model =
    case msg of
        PartFetched name result ->
            refreshCityMeshes
                { model
                    | partCache = Resolve.updateCache name result Parser.parseFile model.partCache
                }

        ViewportResized dims ->
            let
                cam =
                    Camera.setViewportHeight (toFloat dims.height) model.camera

                mCam =
                    Camera.setViewportHeight (toFloat dims.height) model.menuCamera

                sized =
                    { model
                        | viewportWidth = dims.width
                        , viewportHeight = dims.height
                        , camera = cam
                        , menuCamera = mCam
                    }
            in
            case model.builder of
                Just build ->
                    let
                        ( nextBuild, buildCmd ) =
                            Build.resize dims.width dims.height build
                    in
                    ( { sized | builder = Just nextBuild }, Cmd.map BuildMsg buildCmd )

                Nothing ->
                    ( sized, Cmd.none )

        AnimationTick dtMs ->
            let
                dt =
                    min 0.05 (dtMs / 1000.0)

                nextToast =
                    case model.toast of
                        Just ( txt, rem ) ->
                            if rem - dt <= 0 then
                                Nothing

                            else
                                Just ( txt, rem - dt )

                        Nothing ->
                            Nothing

                nextCopiedTimer =
                    max 0 (model.shareCopiedTimer - dt)

                pad =
                    Gamepad.state model.gamepad

                xboxActive =
                    Gamepad.isConnected model.gamepad

                nextCam0 =
                    if model.viewMode == CityPage && model.camera.navigation == Walk then
                        let
                            speed =
                                Camera.walkSpeed model.camera * dt

                            keyFwd =
                                (if model.heldKeys.w then
                                    1

                                 else
                                    0
                                )
                                    - (if model.heldKeys.s then
                                        1

                                       else
                                        0
                                      )

                            keyStrafe =
                                (if model.heldKeys.d then
                                    1

                                 else
                                    0
                                )
                                    - (if model.heldKeys.a then
                                        1

                                       else
                                        0
                                      )

                            padFwd =
                                if xboxActive && abs pad.leftY >= 0.05 then
                                    -pad.leftY

                                else
                                    0

                            padStrafe =
                                if xboxActive && abs pad.leftX >= 0.05 then
                                    pad.leftX

                                else
                                    0

                            fwd =
                                clamp -1.0 1.0 (toFloat keyFwd + padFwd)

                            strafe =
                                clamp -1.0 1.0 (toFloat keyStrafe + padStrafe)
                        in
                        if abs fwd > 0.01 || abs strafe > 0.01 then
                            Camera.moveBy { forward = fwd * speed, right = strafe * speed, up = 0 } model.camera

                        else
                            model.camera

                    else
                        model.camera

                nextCam =
                    if model.viewMode == CityPage && xboxActive && model.openModal == NoModal then
                        let
                            orbited =
                                if abs pad.rightX >= 0.05 || abs pad.rightY >= 0.05 then
                                    let
                                        yaw =
                                            pad.rightX * dt * 2.2

                                        pitch =
                                            -pad.rightY * dt * 1.6
                                    in
                                    if nextCam0.navigation == Walk then
                                        Camera.lookAround yaw pitch nextCam0

                                    else
                                        Camera.orbitBy yaw pitch nextCam0

                                else
                                    nextCam0

                            zoomDelta =
                                (pad.rt - pad.lt) * dt * 1.5
                        in
                        if abs zoomDelta > 0.01 && nextCam0.navigation /= Walk then
                            Camera.zoomByRatio (max 0.5 (1.0 - zoomDelta)) orbited

                        else
                            orbited

                    else
                        nextCam0

                nextMenuCam =
                    if model.viewMode == MainMenuPage && xboxActive && (abs pad.rightX >= 0.05 || abs pad.rightY >= 0.05) then
                        Camera.orbitBy (pad.rightX * dt * 2.2) (-pad.rightY * dt * 1.6) model.menuCamera

                    else if model.viewMode == MainMenuPage && not model.menuDragging then
                        let
                            mc =
                                model.menuCamera
                        in
                        { mc | azimuth = mc.azimuth + dt * 0.16 }

                    else
                        model.menuCamera

                ( nextBuilder, builderCmd ) =
                    case ( model.viewMode, model.builder ) of
                        ( LotEditorPage, Just build ) ->
                            let
                                ( ticked, tickCmd ) =
                                    Build.tickGamepad dt pad build
                            in
                            ( Just ticked, Cmd.map BuildMsg tickCmd )

                        _ ->
                            ( model.builder, Cmd.none )

                ( qualityModel, qualityCmd ) =
                    recordCanvasFrame dtMs model

                ( simModel, simCmd ) =
                    tickSim dt
                        { qualityModel
                            | time = model.time + dt
                            , toast = nextToast
                            , shareCopiedTimer = nextCopiedTimer
                            , camera = nextCam
                            , menuCamera = nextMenuCam
                            , builder = nextBuilder
                        }
            in
            ( simModel
            , Cmd.batch [ qualityCmd, builderCmd, simCmd ]
            )

        QualityLoaded raw ->
            let
                nextModel =
                    { model | quality = Quality.fromString raw }

                tier : QualityTier
                tier =
                    effectiveQuality nextModel
            in
            ( { nextModel
                | frameGuard = FrameGuard.limit (Quality.renderScaleCeiling tier) model.frameGuard
              }
            , Cmd.none
            )

        QualityModeLoaded raw ->
            case Quality.modeFromString raw of
                Just mode ->
                    let
                        nextModel =
                            { model | qualityMode = mode }

                        tier : QualityTier
                        tier =
                            effectiveQuality nextModel

                        nextGuard : FrameGuard
                        nextGuard =
                            if Quality.isAdaptive mode then
                                FrameGuard.limit (Quality.renderScaleCeiling tier) model.frameGuard

                            else
                                FrameGuard.limit (Quality.renderScaleCeiling tier) FrameGuard.init
                    in
                    ( { nextModel
                        | frameGuard = nextGuard
                        , frameMonitor = Quality.initMonitor
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        CycleQualityMode ->
            let
                nextMode : QualityMode
                nextMode =
                    Quality.nextMode model.qualityMode

                nextModel =
                    { model | qualityMode = nextMode }

                tier : QualityTier
                tier =
                    effectiveQuality nextModel
            in
            ( { nextModel
                | frameGuard = FrameGuard.limit (Quality.renderScaleCeiling tier) FrameGuard.init
                , frameMonitor = Quality.initMonitor
              }
            , Cmd.batch
                [ GamePorts.setQualityMode (Quality.modeToString nextMode)
                , GamePorts.qualityTierChanged (Quality.toString tier)
                ]
            )

        QualityStepDown _ ->
            if not (Quality.isAdaptive model.qualityMode) then
                ( model, Cmd.none )

            else
                let
                    current : QualityTier
                    current =
                        effectiveQuality model

                    nextTier : QualityTier
                    nextTier =
                        Quality.stepDown current
                in
                if nextTier == current then
                    ( model, Cmd.none )

                else
                    ( { model
                        | quality = Just nextTier
                        , frameGuard = FrameGuard.limit (Quality.renderScaleCeiling nextTier) model.frameGuard
                      }
                    , GamePorts.qualityTierChanged (Quality.toString nextTier)
                    )

        GotTimeZone tz ->
            ( { model | timeZone = tz }, Cmd.none )

        GotSavedTimestamp posix ->
            let
                nextSaved =
                    Maybe.map (\s -> { s | savedAt = Just posix }) model.savedCity
            in
            ( { model | savedCity = nextSaved }, Cmd.none )

        HashChanged rawHash ->
            if isMenuHash rawHash then
                let
                    ( closedSnap, cancelSnapCmd ) =
                        Snapshot.close GameSnapshot.effects model.snapshot

                    nextPreviewSrc =
                        if model.savedCity /= Nothing then
                            PreviewSaved

                        else
                            PreviewNew

                    updated =
                        { model
                            | viewMode = MainMenuPage
                            , openModal = NoModal
                            , simMenuOpen = False
                            , builder = Nothing
                            , snapshot = closedSnap
                            , menuPreviewSource = nextPreviewSrc
                        }

                    menuReset =
                        { updated | menuCamera = Render.resetCameraForCity (displayedMenuCity updated) updated.viewportHeight }

                    ( refreshed, fetchCmd ) =
                        refreshCityMeshes menuReset
                in
                ( refreshed, Cmd.batch [ fetchCmd, cancelSnapCmd ] )

            else if isCityRouteHash rawHash then
                case model.savedCity of
                    Just saved ->
                        let
                            ( closedSnap, cancelSnapCmd ) =
                                Snapshot.close GameSnapshot.effects model.snapshot

                            updated =
                                { model
                                    | viewMode = CityPage
                                    , city = saved.city
                                    , camera = Render.resetCameraForCity saved.city model.viewportHeight
                                    , selectedLot = openingLot model (defaultLotSelection saved.city)
                                    , openModal = NoModal
                                    , snapshot = closedSnap
                                }

                            ( refreshed, fetchCmd ) =
                                refreshCityMeshes updated
                        in
                        ( refreshed, Cmd.batch [ fetchCmd, cancelSnapCmd ] )

                    Nothing ->
                        ( { model | viewMode = MainMenuPage }, Cmd.none )

            else
                ( model, Cmd.none )

        KeyDown key ->
            case Snapshot.handleEscape GameSnapshot.effects key model.snapshot of
                Just ( closedSnap, cancelSnapCmd ) ->
                    ( { model | snapshot = closedSnap }, cancelSnapCmd )

                Nothing ->
                    if Snapshot.isOpen model.snapshot && not (Snapshot.isFraming model.snapshot) then
                        ( model, Cmd.none )

                    else
                        updateHeldKey True key model

        KeyUp key ->
            updateHeldKey False key model

        MenuCityNameChanged nextName ->
            let
                nextPreview =
                    Templates.cityFromPreset model.language model.menuPreset nextName model.menuGridSize
            in
            ( { model
                | menuCityName = nextName
                , menuCityNameEdited = True
                , menuPreviewSource = PreviewNew
                , menuPreviewCity = nextPreview
              }
            , Cmd.none
            )

        MenuSetSimMode on ->
            let
                switched =
                    { model | menuSimMode = on }
            in
            if on then
                update (MenuPickGridSize Sim.config.simGridSize) switched

            else
                ( switched, sfxCmd "rotate" )

        MenuSetSimRules rules ->
            ( { model | menuSimRules = rules }, sfxCmd "rotate" )

        SetSimSpeed speed ->
            case model.city.mode of
                Sim state ->
                    let
                        oldCity =
                            model.city

                        ( persisted, saveCmd ) =
                            persistLocalCity { model | city = { oldCity | mode = Sim { state | speed = speed } } }
                    in
                    ( persisted, Cmd.batch [ saveCmd, syncFullIfInRoom persisted, sfxCmd "rotate" ] )

                Sandbox ->
                    ( model, Cmd.none )

        CycleSimOverlay ->
            let
                hasLandValue =
                    Sim.simState model.city
                        |> Maybe.map (.rules >> .landValue)
                        |> Maybe.withDefault False

                nextOverlay =
                    case model.simOverlay of
                        NoOverlay ->
                            ZoneTintOverlay

                        ZoneTintOverlay ->
                            if hasLandValue then
                                LandValueOverlay

                            else
                                NoOverlay

                        LandValueOverlay ->
                            NoOverlay
            in
            ( { model | simOverlay = nextOverlay }, sfxCmd "rotate" )

        ToggleSimMenu ->
            if Sim.isSim model.city then
                ( { model | simMenuOpen = not model.simMenuOpen }, Cmd.none )

            else
                ( { model | simMenuOpen = False }, Cmd.none )

        TakeSimLoan ->
            case model.city.mode of
                Sim state ->
                    let
                        oldCity =
                            model.city

                        nextState =
                            Sim.takeBailoutLoan state

                        ( persisted, saveCmd ) =
                            persistLocalCity { model | city = { oldCity | mode = Sim nextState } }
                    in
                    ( persisted, Cmd.batch [ saveCmd, syncFullIfInRoom persisted, sfxCmd "save" ] )

                Sandbox ->
                    ( model, Cmd.none )

        MenuPickGridSize size ->
            let
                clamped =
                    Bounds.clampGridSize size

                nextPreview =
                    Templates.cityFromPreset model.language model.menuPreset model.menuCityName clamped

                updated =
                    { model
                        | menuGridSize = clamped
                        , menuPreviewSource = PreviewNew
                        , menuPreviewCity = nextPreview
                        , menuCamera = Render.resetCameraForCity nextPreview model.viewportHeight
                    }

                ( refreshed, fetchCmd ) =
                    refreshCityMeshes updated
            in
            ( refreshed, Cmd.batch [ fetchCmd, sfxCmd "rotate" ] )

        MenuPickPreset preset ->
            let
                nextPreview =
                    Templates.cityFromPreset model.language preset model.menuCityName model.menuGridSize

                updated =
                    { model
                        | menuPreset = preset
                        , menuPreviewSource = PreviewNew
                        , menuPreviewCity = nextPreview
                        , menuCamera = Render.resetCameraForCity nextPreview model.viewportHeight
                    }

                ( refreshed, fetchCmd ) =
                    refreshCityMeshes updated
            in
            ( refreshed, Cmd.batch [ fetchCmd, sfxCmd "template" ] )

        MenuSetPreviewSource src ->
            let
                updated =
                    { model | menuPreviewSource = src }

                withCam =
                    { updated | menuCamera = Render.resetCameraForCity (displayedMenuCity updated) updated.viewportHeight }
            in
            refreshCityMeshes withCam

        MenuCanvasMouseDown x y ->
            ( { model
                | menuCamera = Camera.onMouseDown x y model.menuCamera
                , menuDragging = True
              }
            , Cmd.none
            )

        MenuCanvasMouseMove x y ->
            if model.menuDragging then
                ( { model | menuCamera = Camera.onMouseMove x y model.menuCamera }, Cmd.none )

            else
                ( model, Cmd.none )

        MenuCanvasMouseUp ->
            ( { model
                | menuCamera = Camera.onMouseUp model.menuCamera
                , menuDragging = False
              }
            , Cmd.none
            )

        MenuCanvasWheel dy ->
            ( { model | menuCamera = Camera.onWheel dy model.menuCamera }, Cmd.none )

        ContinueSavedCity ->
            case model.savedCity of
                Just saved ->
                    let
                        updated =
                            { model
                                | city = saved.city
                                , camera = Render.resetCameraForCity saved.city model.viewportHeight
                                , selectedLot = openingLot model (defaultLotSelection saved.city)
                                , viewMode = CityPage
                                , openModal = NoModal
                            }

                        ( refreshed, fetchCmd ) =
                            refreshCityMeshes updated

                        hashCmd =
                            if refreshed.room.role == LocalSolo then
                                GamePorts.setUrlHash "#/city"

                            else
                                Cmd.none
                    in
                    ( refreshed, Cmd.batch [ fetchCmd, hashCmd, sfxCmd "join" ] )

                Nothing ->
                    update StartNewCity model

        StartNewCity ->
            let
                newCity =
                    configuredNewCity model

                leaveCmd =
                    if model.room.role /= LocalSolo then
                        Ports.leaveCityRoom ()

                    else
                        Cmd.none

                resetRoom =
                    { roomId = ""
                    , role = LocalSolo
                    , status = Disconnected
                    , mySlot = 1
                    , myName = model.room.myName
                    , peers = []
                    }

                updated =
                    { model
                        | city = newCity
                        , camera = Render.resetCameraForCity newCity model.viewportHeight
                        , selectedLot = openingLot model (defaultLotSelection newCity)
                        , viewMode = CityPage
                        , openModal = NoModal
                        , simMenuOpen = False
                        , room = resetRoom
                    }

                ( persisted, saveCmd ) =
                    persistLocalCity updated

                ( refreshed, fetchCmd ) =
                    refreshCityMeshes persisted
            in
            ( refreshed
            , Cmd.batch [ fetchCmd, saveCmd, leaveCmd, GamePorts.setUrlHash "#/city", sfxCmd "template" ]
            )

        ReturnToMainMenu ->
            let
                ( closedSnap, cancelSnapCmd ) =
                    Snapshot.close GameSnapshot.effects model.snapshot

                nextPreviewSrc =
                    if model.savedCity /= Nothing then
                        PreviewSaved

                    else
                        PreviewNew

                updated =
                    { model
                        | viewMode = MainMenuPage
                        , openModal = NoModal
                        , simMenuOpen = False
                        , builder = Nothing
                        , snapshot = closedSnap
                        , menuPreviewSource = nextPreviewSrc
                    }

                withCam =
                    { updated | menuCamera = Render.resetCameraForCity (displayedMenuCity updated) updated.viewportHeight }

                ( refreshed, fetchCmd ) =
                    refreshCityMeshes withCam

                hashCmd =
                    if refreshed.room.role == LocalSolo then
                        GamePorts.setUrlHash "#menu"

                    else
                        Cmd.none
            in
            ( refreshed, Cmd.batch [ fetchCmd, hashCmd, cancelSnapCmd ] )

        MenuHostRoom ->
            let
                hostCity =
                    case ( model.menuPreviewSource, model.savedCity ) of
                        ( PreviewSaved, Just saved ) ->
                            saved.city

                        _ ->
                            configuredNewCity model

                cleanName =
                    cleanBuilderName model.room.myName

                oldRoom =
                    model.room

                updated =
                    { model
                        | city = hostCity
                        , camera = Render.resetCameraForCity hostCity model.viewportHeight
                        , selectedLot = openingLot model (defaultLotSelection hostCity)
                        , openModal = NoModal
                        , room = { oldRoom | myName = cleanName }
                    }

                ( refreshed, fetchCmd ) =
                    refreshCityMeshes updated

                targetRoomId =
                    if model.room.role /= LocalSolo && not (String.isEmpty (String.trim model.room.roomId)) then
                        model.room.roomId

                    else
                        ""
            in
            ( refreshed
            , Cmd.batch
                [ fetchCmd
                , Ports.createCityRoom
                    { roomId = targetRoomId
                    , name = cleanName
                    , city = Persistence.encodeCityValue hostCity
                    }
                ]
            )

        EnterRoomCity ->
            let
                updated =
                    { model
                        | viewMode = CityPage
                        , camera = Render.resetCameraForCity model.city model.viewportHeight
                        , selectedLot = openingLot model (defaultLotSelection model.city)
                        , openModal = NoModal
                    }
            in
            refreshCityMeshes updated

        BuilderNameChanged rawName ->
            let
                oldRoom =
                    model.room
            in
            ( { model | room = { oldRoom | myName = rawName } }, Cmd.none )

        SetLanguage nextLang ->
            applyLanguageChange nextLang model

        CityNameChanged nextName ->
            let
                oldCity =
                    model.city

                nextCity =
                    { oldCity | cityName = nextName, version = oldCity.version + 1 }

                ( persisted, saveCmd ) =
                    persistLocalCity (warnIfOfflineRoom { model | city = nextCity })
            in
            ( persisted
            , Cmd.batch [ saveCmd, syncFullIfInRoom persisted ]
            )

        ResizeGrid size ->
            let
                clamped =
                    Bounds.clampGridSize size

                oldCity =
                    model.city

                filteredLots =
                    Dict.filter (\( r, c ) _ -> r < clamped && c < clamped) oldCity.lots

                nextCity =
                    { oldCity | cols = clamped, rows = clamped, lots = filteredLots, version = oldCity.version + 1 }

                updated =
                    { model
                        | city = nextCity
                        , camera = Render.resetCameraForCity nextCity model.viewportHeight
                        , selectedLot = Nothing
                    }

                ( persisted, saveCmd ) =
                    persistLocalCity (warnIfOfflineRoom updated)
            in
            ( persisted
            , Cmd.batch [ saveCmd, syncFullIfInRoom persisted, sfxCmd "rotate" ]
            )

        CanvasPointerDown pointerId x y btn shift ->
            if Snapshot.isOpen model.snapshot && not (Snapshot.isFraming model.snapshot) then
                ( model, Cmd.none )

            else
                let
                    pointers =
                        Dict.insert pointerId ( x, y ) model.canvasPointers
                in
                case Dict.values pointers of
                    [ _ ] ->
                        ( { model
                            | camera = Camera.onMouseDown x y model.camera
                            , canvasDrag = Orbiting { startX = x, startY = y, travel = 0, pan = btn /= 0 || shift }
                            , canvasPointers = pointers
                          }
                        , Cmd.none
                        )

                    [ a, b ] ->
                        -- The second finger turns the drag into a pinch.
                        ( { model
                            | camera = Camera.onMouseUp model.camera
                            , canvasDrag = Pinching (pinchOf a b)
                            , canvasPointers = pointers
                          }
                        , Cmd.none
                        )

                    _ ->
                        ( { model | canvasPointers = pointers }, Cmd.none )

        CanvasPointerMove pointerId x y ->
            if Snapshot.isOpen model.snapshot && not (Snapshot.isFraming model.snapshot) then
                ( model, Cmd.none )

            else if Dict.member pointerId model.canvasPointers then
                let
                    pointers =
                        Dict.insert pointerId ( x, y ) model.canvasPointers
                in
                case model.canvasDrag of
                    Orbiting drag ->
                        let
                            ( lx, ly ) =
                                Maybe.withDefault ( x, y ) model.camera.lastMousePos

                            dx =
                                x - lx

                            dy =
                                y - ly

                            cam =
                                model.camera

                            nextCam =
                                if drag.pan then
                                    Camera.onPan dx dy { cam | lastMousePos = Just ( x, y ) }

                                else
                                    Camera.onMouseMove x y cam

                            nextTravel =
                                drag.travel + sqrt (dx * dx + dy * dy)
                        in
                        ( { model
                            | camera = nextCam
                            , canvasDrag = Orbiting { drag | travel = nextTravel }
                            , canvasPointers = pointers
                          }
                        , Cmd.none
                        )

                    Pinching pinch ->
                        case Dict.values pointers of
                            [ a, b ] ->
                                let
                                    next =
                                        pinchOf a b
                                in
                                ( { model
                                    | camera = pinchCamera pinch next model.camera
                                    , canvasDrag = Pinching next
                                    , canvasPointers = pointers
                                  }
                                , Cmd.none
                                )

                            _ ->
                                ( { model | canvasPointers = pointers }, Cmd.none )

                    NoCanvasDrag ->
                        ( { model | canvasPointers = pointers }, Cmd.none )

            else if Dict.isEmpty model.canvasPointers && not (Snapshot.isOpen model.snapshot) then
                -- A mouse moving with no button held: hover.
                ( { model | hoveredLot = Render.pickLotAt model.camera model.viewportWidth model.viewportHeight x y model.city }
                , Cmd.none
                )

            else
                ( model, Cmd.none )

        CanvasPointerUp pointerId x y ->
            if Snapshot.isOpen model.snapshot then
                ( releaseCanvasPointer pointerId model, Cmd.none )

            else
                case ( model.canvasDrag, Dict.member pointerId model.canvasPointers ) of
                    ( Orbiting drag, True ) ->
                        let
                            clicked =
                                drag.travel < 6.0

                            picked =
                                if clicked then
                                    Render.pickLotAt model.camera model.viewportWidth model.viewportHeight x y model.city

                                else
                                    model.selectedLot

                            focusCmd =
                                if clicked then
                                    Ports.sendLotFocus (Persistence.encodeLotFocus picked)

                                else
                                    Cmd.none
                        in
                        ( { model
                            | camera = Camera.onMouseUp model.camera
                            , canvasDrag = NoCanvasDrag
                            , canvasPointers = Dict.remove pointerId model.canvasPointers
                            , selectedLot = picked
                            , showLotTemplates =
                                if clicked && picked /= model.selectedLot then
                                    False

                                else
                                    model.showLotTemplates
                          }
                        , focusCmd
                        )

                    _ ->
                        ( releaseCanvasPointer pointerId model, Cmd.none )

        CanvasPointerCancel pointerId ->
            ( releaseCanvasPointer pointerId model, Cmd.none )

        CanvasDoubleClick x y ->
            if Snapshot.isOpen model.snapshot then
                ( model, Cmd.none )

            else
                case Render.pickLotAt model.camera model.viewportWidth model.viewportHeight x y model.city of
                    Just coord ->
                        openEditorForLot coord { model | selectedLot = Just coord }

                    Nothing ->
                        ( model, Cmd.none )

        CanvasWheel dy ->
            if Snapshot.isOpen model.snapshot && not (Snapshot.isFraming model.snapshot) then
                ( model, Cmd.none )

            else
                let
                    nextCam =
                        if model.camera.navigation == Walk then
                            Camera.dollyBy (-dy * 0.4) model.camera

                        else
                            Camera.onWheel dy model.camera
                in
                ( { model | camera = nextCam }, Cmd.none )

        GlobePress pt ->
            ( { model | globeDrag = Just (CameraGlobe.startDrag model.camera pt) }, Cmd.none )

        GlobeMove pt ->
            case model.globeDrag of
                Just drag ->
                    let
                        ( ( dAz, dEl ), nextDrag ) =
                            CameraGlobe.moveDrag drag pt
                    in
                    ( { model | camera = Camera.orbitBy dAz dEl model.camera, globeDrag = Just nextDrag }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        GlobeRelease ->
            case model.globeDrag of
                Just drag ->
                    let
                        nextCam =
                            case CameraGlobe.releaseDrag model.camera drag of
                                Just ( dAz, dEl ) ->
                                    Camera.orbitBy dAz dEl model.camera

                                Nothing ->
                                    model.camera
                    in
                    ( { model | camera = nextCam, globeDrag = Nothing }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        GlobeZoom level ->
            let
                delta : Float
                delta =
                    CameraGlobe.wheelDeltaForZoom model.camera level
            in
            ( { model | camera = Camera.onWheel delta model.camera }, Cmd.none )

        GlobeZoomDone ->
            ( model, Cmd.none )

        GlobeReset ->
            ( { model | camera = Render.resetCameraForCity model.city model.viewportHeight }, Cmd.none )

        SetCameraMode mode ->
            let
                nextCam =
                    case mode of
                        CityView.OrbitMode ->
                            Render.resetCameraForCity model.city model.viewportHeight

                        CityView.WalkMode ->
                            if model.camera.navigation == Walk then
                                model.camera

                            else
                                Camera.enterWalk 0.0 model.camera

                        CityView.TopDownMode ->
                            Render.topDownCameraForCity model.city model.viewportHeight
            in
            ( { model | camera = nextCam }, Cmd.none )

        EditSelectedLot ->
            case model.selectedLot of
                Just coord ->
                    openEditorForLot coord model

                Nothing ->
                    ( model, Cmd.none )

        RotateSelectedLot ->
            case model.selectedLot of
                Just coord ->
                    case Dict.get ( coord.row, coord.col ) model.city.lots of
                        Just el ->
                            let
                                ts =
                                    model.timestampCounter + 1

                                nextEl =
                                    { el | rotation = modBy 4 (el.rotation + 1), updatedAt = ts, updatedBy = model.room.myName }
                            in
                            applyLocalLotChange coord (Just nextEl) { model | timestampCounter = ts } "rotate"

                        Nothing ->
                            ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        CopySelectedLot ->
            case model.selectedLot of
                Just coord ->
                    case Dict.get ( coord.row, coord.col ) model.city.lots of
                        Just el ->
                            ( { model | clipboard = Just el, toast = Just ( CityI18n.tr model.language "Copied lot!" "Tontti kopioitu!", 2.5 ) }
                            , sfxCmd "snap"
                            )

                        Nothing ->
                            ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        PasteSelectedLot ->
            case ( model.selectedLot, model.clipboard ) of
                ( Just coord, Just clip ) ->
                    let
                        ts =
                            model.timestampCounter + 1

                        nextEl =
                            { clip
                                | id = clip.id ++ "-p" ++ String.fromInt ts
                                , updatedAt = ts
                                , updatedBy = model.room.myName
                            }
                    in
                    applyLocalLotChange coord (Just nextEl) { model | timestampCounter = ts } "snap"

                _ ->
                    ( model, Cmd.none )

        ClearSelectedLot ->
            case model.selectedLot of
                Just coord ->
                    applyLocalLotChange coord Nothing model "delete"

                Nothing ->
                    ( model, Cmd.none )

        StampTemplate tmpl ->
            case model.selectedLot of
                Just coord ->
                    let
                        ts =
                            model.timestampCounter + 1

                        el =
                            Templates.elementFromTemplate model.language ts model.room.myName 0 tmpl
                    in
                    applyLocalLotChange coord (Just el) { model | timestampCounter = ts } "template"

                Nothing ->
                    ( model, Cmd.none )

        ToggleLotTemplates ->
            ( { model | showLotTemplates = not model.showLotTemplates }, Cmd.none )

        DeselectLot ->
            ( { model | selectedLot = Nothing, showLotTemplates = False }, Ports.sendLotFocus Encode.null )

        CityViewNoOp ->
            ( model, Cmd.none )

        ToggleModal nextModal ->
            let
                toggled =
                    if model.openModal == nextModal then
                        NoModal

                    else
                        nextModal
            in
            ( { model
                | openModal = toggled
                , simMenuOpen =
                    if toggled /= NoModal then
                        False

                    else
                        model.simMenuOpen
              }
            , Cmd.none
            )

        HostRoom ->
            let
                targetRoomId =
                    if model.room.role /= LocalSolo && not (String.isEmpty (String.trim model.room.roomId)) then
                        model.room.roomId

                    else
                        ""
            in
            ( { model | openModal = NoModal }
            , Ports.createCityRoom
                { roomId = targetRoomId
                , name = cleanBuilderName model.room.myName
                , city = Persistence.encodeCityValue model.city
                }
            )

        JoinRoom ->
            let
                code =
                    String.trim model.roomCodeInput
            in
            if String.isEmpty code then
                ( model, Cmd.none )

            else
                ( { model | openModal = NoModal }
                , Ports.joinCityRoom { roomId = code, name = cleanBuilderName model.room.myName }
                )

        LeaveRoom ->
            let
                hashCmd =
                    case model.viewMode of
                        MainMenuPage ->
                            GamePorts.setUrlHash "#menu"

                        _ ->
                            GamePorts.setUrlHash "#/city"
            in
            ( { model
                | room = { roomId = "", role = LocalSolo, status = Disconnected, mySlot = 1, myName = model.room.myName, peers = [] }
                , openModal = NoModal
              }
            , Cmd.batch [ Ports.leaveCityRoom (), hashCmd ]
            )

        RoomCodeInput raw ->
            ( { model | roomCodeInput = raw }, Cmd.none )

        CopyRoomLink ->
            let
                url =
                    MainMenu.makeCityRoomUrl model.baseUrl model.room.roomId
            in
            ( { model
                | toast = Just ( CityI18n.roomCopiedToast model.language model.room.roomId, 3.0 )
                , shareCopiedTimer = 2.5
              }
            , GamePorts.copyShareUrl url
            )

        RoomStateChanged raw ->
            case Persistence.decodeRoomState raw of
                InRoom room ->
                    let
                        justJoined =
                            model.room.status /= Connected && room.status == Connected

                        hashCmd =
                            if not (String.isEmpty (String.trim room.roomId)) && room.roomId /= model.room.roomId then
                                GamePorts.setUrlHash ("#/city/" ++ room.roomId)

                            else
                                Cmd.none
                    in
                    ( { model | room = room }
                    , Cmd.batch
                        [ hashCmd
                        , if justJoined then
                            sfxCmd "join"

                          else
                            Cmd.none
                        ]
                    )

                NoRoom ->
                    ( { model | room = { roomId = "", role = LocalSolo, status = Disconnected, mySlot = 1, myName = model.room.myName, peers = [] } }
                    , Cmd.none
                    )

                Unreadable ->
                    ( model, Cmd.none )

        RemoteSnapshotReceived raw ->
            case Decode.decodeValue Persistence.decodeCityValue raw of
                Ok remoteCity ->
                    let
                        oldCity =
                            model.city

                        switchingFromMenu =
                            model.viewMode == MainMenuPage && model.room.role == RoomGuest

                        dimsChanged =
                            remoteCity.cols /= oldCity.cols || remoteCity.rows /= oldCity.rows

                        lotsChanged =
                            remoteCity.lots /= oldCity.lots

                        nextViewMode =
                            if switchingFromMenu then
                                CityPage

                            else
                                model.viewMode

                        nextCamera =
                            if switchingFromMenu || dimsChanged || remoteCity.cityName /= oldCity.cityName then
                                Render.resetCameraForCity remoteCity model.viewportHeight

                            else
                                model.camera

                        nextSelected =
                            if switchingFromMenu || dimsChanged then
                                openingLot model (defaultLotSelection remoteCity)

                            else
                                model.selectedLot

                        nextBuilder =
                            model.builder
                                |> Maybe.map (Build.setBudget (Sim.simState remoteCity |> Maybe.map .funds))

                        updated =
                            { model
                                | city = remoteCity
                                , camera = nextCamera
                                , selectedLot = nextSelected
                                , viewMode = nextViewMode
                                , builder = nextBuilder
                            }

                        ( persisted, saveCmd ) =
                            persistLocalCity updated

                        ( refreshed, fetchCmd ) =
                            if switchingFromMenu || dimsChanged || lotsChanged then
                                refreshCityMeshes persisted

                            else
                                ( persisted, Cmd.none )
                    in
                    ( refreshed, Cmd.batch [ fetchCmd, saveCmd ] )

                Err _ ->
                    ( model, Cmd.none )

        RemoteLotUpdated raw ->
            case Decode.decodeValue Persistence.decodeRemoteLotUpdate raw of
                Ok upd ->
                    let
                        validLot =
                            case upd.element of
                                Just el ->
                                    Bounds.isDocumentValid (Document.parse el.ldrawText)

                                Nothing ->
                                    True

                        inBounds =
                            upd.row >= 0 && upd.col >= 0 && upd.row < model.city.rows && upd.col < model.city.cols

                        applyRemote oldCity nextMode =
                            let
                                nextLots =
                                    case upd.element of
                                        Just el ->
                                            Dict.insert ( upd.row, upd.col ) el oldCity.lots

                                        Nothing ->
                                            Dict.remove ( upd.row, upd.col ) oldCity.lots

                                nextCity =
                                    { oldCity | lots = nextLots, mode = nextMode, version = oldCity.version + 1 }

                                ( persisted, saveCmd ) =
                                    persistLocalCity { model | city = nextCity }

                                ( refreshed, fetchCmd ) =
                                    refreshCityMeshes persisted
                            in
                            ( refreshed, fetchCmd, saveCmd )
                    in
                    case model.city.mode of
                        Sim state ->
                            if model.room.role == RoomHost then
                                if validLot && inBounds && not state.bankrupt then
                                    let
                                        cost =
                                            Sim.totalLotChangeCost state (Dict.get ( upd.row, upd.col ) model.city.lots) upd.element
                                    in
                                    case Sim.tryCharge cost state of
                                        Sim.Charged charged ->
                                            let
                                                ( refreshed, fetchCmd, saveCmd ) =
                                                    applyRemote model.city (Sim charged)
                                            in
                                            ( refreshed, Cmd.batch [ fetchCmd, saveCmd, syncFullIfInRoom refreshed ] )

                                        Sim.CannotAfford _ ->
                                            ( model, syncFullIfInRoom model )

                                else
                                    ( model, syncFullIfInRoom model )

                            else if validLot && inBounds then
                                let
                                    ( refreshed, fetchCmd, saveCmd ) =
                                        applyRemote model.city model.city.mode
                                in
                                ( refreshed, Cmd.batch [ fetchCmd, saveCmd ] )

                            else
                                ( model, Cmd.none )

                        Sandbox ->
                            if validLot then
                                let
                                    ( refreshed, fetchCmd, saveCmd ) =
                                        applyRemote model.city Sandbox
                                in
                                ( refreshed, Cmd.batch [ fetchCmd, saveCmd ] )

                            else
                                ( model, Cmd.none )

                Err _ ->
                    ( model, Cmd.none )

        RoomError err ->
            ( { model | toast = Just ( err, 4.0 ) }, sfxCmd "error" )

        LoadStarterCity ->
            let
                baseStarter =
                    Templates.defaultStarterCity model.language

                nextCity =
                    case model.city.mode of
                        Sim state ->
                            { baseStarter | mode = Sim (Sim.newStateWithRules state.rules) }

                        Sandbox ->
                            baseStarter

                updated =
                    { model
                        | city = nextCity
                        , camera = Render.resetCameraForCity nextCity model.viewportHeight
                        , openModal = NoModal
                        , selectedLot = openingLot model (Just (LotCoord 1 1))
                    }

                ( persisted, saveCmd ) =
                    persistLocalCity (warnIfOfflineRoom updated)

                ( refreshed, fetchCmd ) =
                    refreshCityMeshes persisted
            in
            ( refreshed, Cmd.batch [ fetchCmd, saveCmd, syncFullIfInRoom refreshed, sfxCmd "template" ] )

        NewEmptyCity ->
            let
                baseEmpty =
                    Templates.blankCity (CityI18n.title model.language) model.city.cols model.city.rows

                nextCity =
                    case model.city.mode of
                        Sim state ->
                            { baseEmpty | mode = Sim (Sim.newStateWithRules state.rules) }

                        Sandbox ->
                            baseEmpty

                updated =
                    { model
                        | city = nextCity
                        , camera = Render.resetCameraForCity nextCity model.viewportHeight
                        , openModal = NoModal
                        , selectedLot = openingLot model (Just (LotCoord 0 0))
                    }

                ( persisted, saveCmd ) =
                    persistLocalCity (warnIfOfflineRoom updated)

                ( refreshed, fetchCmd ) =
                    refreshCityMeshes persisted
            in
            ( refreshed, Cmd.batch [ fetchCmd, saveCmd, syncFullIfInRoom refreshed, sfxCmd "clear" ] )

        ExportMpd ->
            ( { model | openModal = NoModal, toast = Just ( CityI18n.tr model.language "Exported city .mpd" "Kaupunki viety .mpd-tiedostona", 3.0 ) }
            , Ports.downloadCityFile
                { filename = slugify model.city.cityName ++ ".mpd"
                , content = Ingest.exportCityMpd model.city
                , mimeType = "text/plain;charset=utf-8"
                }
            )

        ExportJson ->
            ( { model | openModal = NoModal, toast = Just ( CityI18n.tr model.language "Exported city JSON" "Kaupunki viety JSON-tiedostona", 3.0 ) }
            , Ports.downloadCityFile
                { filename = slugify model.city.cityName ++ ".json"
                , content = Persistence.encodeCityJson model.city
                , mimeType = "application/json;charset=utf-8"
                }
            )

        RequestImportJson ->
            ( { model | openModal = NoModal }, Ports.requestCityJsonImport () )

        JsonImported raw ->
            case Persistence.decodeCityJson raw of
                Ok imported ->
                    let
                        wasMenu =
                            model.viewMode == MainMenuPage

                        updated =
                            { model
                                | city = imported
                                , camera = Render.resetCameraForCity imported model.viewportHeight
                                , selectedLot = openingLot model (defaultLotSelection imported)
                                , viewMode =
                                    if wasMenu then
                                        CityPage

                                    else
                                        model.viewMode
                                , toast = Just ( CityI18n.tr model.language "City imported!" "Kaupunki tuotu!", 3.0 )
                            }

                        ( persisted, saveCmd ) =
                            persistLocalCity updated

                        ( refreshed, fetchCmd ) =
                            refreshCityMeshes persisted

                        hashCmd =
                            if wasMenu && refreshed.room.role == LocalSolo then
                                GamePorts.setUrlHash "#/city"

                            else
                                Cmd.none
                    in
                    ( refreshed, Cmd.batch [ fetchCmd, saveCmd, syncFullIfInRoom refreshed, hashCmd, sfxCmd "save" ] )

                Err _ ->
                    ( { model | toast = Just ( CityI18n.tr model.language "Invalid city JSON file." "Virheellinen kaupunki-JSON.", 4.0 ) }
                    , sfxCmd "error"
                    )

        ToggleLanguage ->
            let
                nextLang =
                    case model.language of
                        Fi ->
                            En

                        En ->
                            Fi
            in
            applyLanguageChange nextLang model

        ToggleFullscreen ->
            ( model, GamePorts.toggleFullscreen () )

        FullscreenChanged fs ->
            ( { model | isFullscreen = fs }, Cmd.none )

        ToggleMute ->
            let
                nextMuted =
                    not model.audioMuted
            in
            ( { model | audioMuted = nextMuted }, GamePorts.setAudioMuted nextMuted )

        BuildMsg bMsg ->
            case model.builder of
                Just build ->
                    let
                        ( nextBuild, buildCmd, outcome ) =
                            Build.update bMsg build
                    in
                    applyBuildOutcome nextBuild buildCmd outcome model

                Nothing ->
                    ( model, Cmd.none )

        QrCodeScanned raw ->
            case ( model.viewMode, model.builder ) of
                ( LotEditorPage, Just build ) ->
                    let
                        ( nextBuild, buildCmd, outcome ) =
                            Build.update (Build.ScannedCode raw) build
                    in
                    applyBuildOutcome nextBuild buildCmd outcome model

                _ ->
                    ( model, Cmd.none )

        QrScannerError err ->
            case ( model.viewMode, model.builder ) of
                ( LotEditorPage, Just build ) ->
                    let
                        ( nextBuild, buildCmd, outcome ) =
                            Build.update (Build.ScannerFailed err) build
                    in
                    applyBuildOutcome nextBuild buildCmd outcome model

                _ ->
                    ( model, Cmd.none )

        GamepadUpdated raw ->
            handleGamepadUpdate raw model

        OpenCitySnapshot ->
            ( { model
                | snapshot = Snapshot.open { filename = slugify model.city.cityName ++ "-render.png" }
                , openModal = NoModal
                , simMenuOpen = False
                , hoveredLot = Nothing
                , globeDrag = Nothing
              }
            , Cmd.none
            )

        CitySnapshotMsg sMsg ->
            let
                ( nextSnapshot, snapCmd ) =
                    Snapshot.update
                        { effects = GameSnapshot.effects
                        , viewSize = { width = model.viewportWidth, height = model.viewportHeight }
                        , buildScene =
                            \_ ->
                                { camera = model.camera
                                , lightDirection = Just Render.citySunDir
                                , triangles = Render.citySnapshotTriangles model.city model.partCache model.meshes
                                , framesExtraTriangles = Nothing
                                }
                        , animMotion = Nothing
                        }
                        sMsg
                        model.snapshot
            in
            ( { model | snapshot = nextSnapshot }, snapCmd )


applyBuildOutcome : Build.Model -> Cmd Build.Msg -> Build.Outcome -> Model -> ( Model, Cmd Msg )
applyBuildOutcome nextBuild buildCmd outcome model =
    let
        handBackCamera : LotCoord -> Int -> Camera
        handBackCamera coord rotation =
            let
                worldCam =
                    Render.worldCameraForLot model.city coord rotation (Build.camera nextBuild)

                center =
                    Bounds.lotWorldCenter model.city.cols model.city.rows coord

                baseCam =
                    model.camera
            in
            { baseCam
                | azimuth = worldCam.azimuth
                , elevation = clamp 0.15 1.45 worldCam.elevation
                , target = vec3 center.x 0.0 center.z
                , navigation = Orbit
                , dragging = False
                , lastMousePos = Nothing
            }
    in
    case outcome of
        Build.Stay ->
            ( { model | builder = Just nextBuild }, Cmd.map BuildMsg buildCmd )

        Build.Cancelled ->
            let
                existingRot =
                    Dict.get ( nextBuild.coord.row, nextBuild.coord.col ) model.city.lots
                        |> Maybe.map .rotation
                        |> Maybe.withDefault 0
            in
            ( { model
                | viewMode = CityPage
                , builder = Nothing
                , camera = handBackCamera nextBuild.coord existingRot
              }
            , Cmd.none
            )

        Build.Saved saved ->
            let
                ts =
                    model.timestampCounter + 1

                ldrawStr =
                    Writer.writeDocument saved.document

                existingRot =
                    Dict.get ( saved.coord.row, saved.coord.col ) model.city.lots
                        |> Maybe.map .rotation
                        |> Maybe.withDefault 0

                nextEl : LotElement
                nextEl =
                    { id = "lot-" ++ String.fromInt saved.coord.row ++ "-" ++ String.fromInt saved.coord.col ++ "-" ++ String.fromInt ts
                    , name = saved.name
                    , category =
                        -- Keep the type the template or the editor's picker set;
                        -- guess only when it was left to "detect".
                        case saved.category of
                            City.Types.Custom ->
                                Stats.inferCategory saved.document saved.heightPlates

                            chosen ->
                                chosen
                    , ldrawText = ldrawStr
                    , document = saved.document
                    , contentHash = hashLdrawText ldrawStr
                    , templateId = saved.templateId
                    , rotation = existingRot
                    , updatedAt = ts
                    , updatedBy = model.room.myName
                    , partCount = saved.partCount
                    , heightPlates = saved.heightPlates
                    }

                ( afterLot, lotCmd ) =
                    applyLocalLotChange saved.coord
                        (Just nextEl)
                        { model
                            | viewMode = CityPage
                            , builder = Nothing
                            , timestampCounter = ts
                            , camera = handBackCamera saved.coord existingRot
                        }
                        "save"

                carryCmd : Cmd Msg
                carryCmd =
                    GamePorts.carryBuildToClub
                        { game = "city"
                        , hash = Ingest.encodeElementLink saved.document
                        , title = saved.name
                        }
            in
            ( afterLot, Cmd.batch [ Cmd.map BuildMsg buildCmd, lotCmd, carryCmd ] )


handleGamepadUpdate : Gamepad.State -> Model -> ( Model, Cmd Msg )
handleGamepadUpdate raw model =
    if raw.slot /= 0 then
        ( model, Cmd.none )

    else
        let
            ( nextPad, edges ) =
                Gamepad.update raw model.gamepad

            xbox =
                Gamepad.isConnected nextPad

            m1 =
                { model | gamepad = nextPad }

            nextCycle options current =
                case options of
                    [] ->
                        current

                    first :: _ ->
                        let
                            findNext list =
                                case list of
                                    x :: y :: _ ->
                                        if x == current then
                                            y

                                        else
                                            findNext (List.drop 1 list)

                                    _ ->
                                        first
                        in
                        findNext options
        in
        case ( m1.viewMode, m1.builder ) of
            ( LotEditorPage, Just build ) ->
                let
                    synced =
                        Build.setXboxConnected xbox build

                    ( nextBuild, buildCmd, outcome ) =
                        Build.handleGamepad (Gamepad.state nextPad) edges synced
                in
                applyBuildOutcome nextBuild buildCmd outcome m1

            ( MainMenuPage, _ ) ->
                let
                    focusOrder =
                        (if m1.savedCity /= Nothing then
                            [ FocusContinue, FocusPreviewToggle ]

                         else
                            []
                        )
                            ++ [ FocusGridSize, FocusPreset, FocusStartNew, FocusImportJson, FocusCollabAction, FocusQualityMode, FocusLanguage ]
                            ++ (if Gamepad.isConnected nextPad then
                                    [ FocusFullscreen ]

                                else
                                    []
                               )
                            ++ [ FocusMute ]

                    stepFocus dir m =
                        let
                            ordered =
                                if dir >= 0 then
                                    focusOrder

                                else
                                    List.reverse focusOrder
                        in
                        ( { m | menuFocus = nextCycle ordered m.menuFocus }, Cmd.none )

                    activateFocus m =
                        case m.menuFocus of
                            FocusContinue ->
                                update ContinueSavedCity m

                            FocusPreviewToggle ->
                                let
                                    nextSrc =
                                        if m.menuPreviewSource == PreviewSaved then
                                            PreviewNew

                                        else
                                            PreviewSaved
                                in
                                update (MenuSetPreviewSource nextSrc) m

                            FocusGridSize ->
                                update (MenuPickGridSize (nextCycle [ 4, 5, 6, 8 ] m.menuGridSize)) m

                            FocusPreset ->
                                update (MenuPickPreset (nextCycle Templates.allPresets m.menuPreset)) m

                            FocusStartNew ->
                                update StartNewCity m

                            FocusImportJson ->
                                update RequestImportJson m

                            FocusCollabAction ->
                                if m.room.role == LocalSolo then
                                    update MenuHostRoom m

                                else if m.room.status == Disconnected then
                                    update MenuHostRoom m

                                else
                                    update EnterRoomCity m

                            FocusQualityMode ->
                                update CycleQualityMode m

                            FocusLanguage ->
                                update ToggleLanguage m

                            FocusFullscreen ->
                                update ToggleFullscreen m

                            FocusMute ->
                                update ToggleMute m
                in
                if edges.back then
                    update ToggleMute m1

                else if edges.start then
                    if m1.savedCity /= Nothing then
                        update ContinueSavedCity m1

                    else
                        update StartNewCity m1

                else if edges.x then
                    if m1.room.role /= LocalSolo && m1.room.status /= Disconnected then
                        update CopyRoomLink m1

                    else
                        update StartNewCity m1

                else if edges.y then
                    if m1.room.role == LocalSolo || m1.room.status == Disconnected then
                        update MenuHostRoom m1

                    else
                        update EnterRoomCity m1

                else if edges.b && m1.room.role /= LocalSolo then
                    update LeaveRoom m1

                else if edges.lb || edges.rb then
                    if m1.savedCity /= Nothing then
                        let
                            nextSrc =
                                if m1.menuPreviewSource == PreviewSaved then
                                    PreviewNew

                                else
                                    PreviewSaved
                        in
                        update (MenuSetPreviewSource nextSrc) m1

                    else
                        let
                            orderedPresets =
                                if edges.rb then
                                    Templates.allPresets

                                else
                                    List.reverse Templates.allPresets
                        in
                        update (MenuPickPreset (nextCycle orderedPresets m1.menuPreset)) m1

                else if Gamepad.navLeft edges || Gamepad.navUp edges then
                    stepFocus -1 m1

                else if Gamepad.navRight edges || Gamepad.navDown edges then
                    stepFocus 1 m1

                else if edges.a then
                    activateFocus m1

                else
                    ( m1, Cmd.none )

            _ ->
                case ( Snapshot.isOpen m1.snapshot, m1.openModal ) of
                    ( True, _ ) ->
                        if edges.b then
                            let
                                ( closedSnap, cancelSnapCmd ) =
                                    Snapshot.close GameSnapshot.effects m1.snapshot
                            in
                            ( { m1 | snapshot = closedSnap }, cancelSnapCmd )

                        else
                            ( m1, Cmd.none )

                    ( False, CityView.NoModal ) ->
                        if m1.showLotTemplates then
                            let
                                totalTmpl =
                                    max 1 (List.length Templates.all)
                            in
                            if edges.b || edges.x then
                                update ToggleLotTemplates m1

                            else if Gamepad.navLeft edges || Gamepad.navUp edges then
                                ( { m1 | templateCursor = modBy totalTmpl (m1.templateCursor - 1) }, Cmd.none )

                            else if Gamepad.navRight edges || Gamepad.navDown edges then
                                ( { m1 | templateCursor = modBy totalTmpl (m1.templateCursor + 1) }, Cmd.none )

                            else if edges.a then
                                case Templates.all |> List.drop (modBy totalTmpl m1.templateCursor) |> List.head of
                                    Just tmpl ->
                                        update (StampTemplate tmpl) { m1 | showLotTemplates = False }

                                    Nothing ->
                                        ( m1, Cmd.none )

                            else
                                ( m1, Cmd.none )

                        else if edges.start then
                            update (ToggleModal CityFileModal) { m1 | modalCursor = 0 }

                        else if edges.back then
                            update ReturnToMainMenu m1

                        else if edges.l3 then
                            update ToggleMute m1

                        else if edges.r3 then
                            update GlobeReset m1

                        else if edges.lb || edges.rb then
                            let
                                curMode =
                                    if m1.camera.navigation == Walk then
                                        CityView.WalkMode

                                    else if Render.isTopDownCamera m1.camera then
                                        CityView.TopDownMode

                                    else
                                        CityView.OrbitMode

                                order =
                                    if edges.rb then
                                        [ CityView.OrbitMode, CityView.WalkMode, CityView.TopDownMode ]

                                    else
                                        [ CityView.TopDownMode, CityView.WalkMode, CityView.OrbitMode ]
                            in
                            update (SetCameraMode (nextCycle order curMode)) m1

                        else if edges.b then
                            if m1.camera.navigation == Walk then
                                update (SetCameraMode CityView.OrbitMode) m1

                            else if m1.selectedLot /= Nothing then
                                update DeselectLot m1

                            else
                                ( m1, Cmd.none )

                        else if edges.a then
                            let
                                ensured =
                                    case m1.selectedLot of
                                        Just _ ->
                                            m1

                                        Nothing ->
                                            { m1 | selectedLot = defaultLotSelection m1.city }
                            in
                            update EditSelectedLot ensured

                        else if edges.y then
                            update RotateSelectedLot m1

                        else if edges.x then
                            let
                                ensured =
                                    case m1.selectedLot of
                                        Just _ ->
                                            m1

                                        Nothing ->
                                            { m1 | selectedLot = defaultLotSelection m1.city }
                            in
                            update ToggleLotTemplates { ensured | templateCursor = 0 }

                        else
                            let
                                dCol =
                                    if edges.dpadLeft || (m1.camera.navigation /= Walk && edges.stickLeft) then
                                        -1

                                    else if edges.dpadRight || (m1.camera.navigation /= Walk && edges.stickRight) then
                                        1

                                    else
                                        0

                                dRow =
                                    if edges.dpadUp || (m1.camera.navigation /= Walk && edges.stickUp) then
                                        -1

                                    else if edges.dpadDown || (m1.camera.navigation /= Walk && edges.stickDown) then
                                        1

                                    else
                                        0
                            in
                            if dCol /= 0 || dRow /= 0 then
                                let
                                    cur =
                                        Maybe.withDefault (LotCoord 0 0) m1.selectedLot

                                    nextCoord =
                                        LotCoord
                                            (modBy (max 1 m1.city.rows) (cur.row + dRow))
                                            (modBy (max 1 m1.city.cols) (cur.col + dCol))
                                in
                                ( { m1 | selectedLot = Just nextCoord, showLotTemplates = False }
                                , Ports.sendLotFocus (Persistence.encodeLotFocus (Just nextCoord))
                                )

                            else
                                ( m1, Cmd.none )

                    ( False, modalTab ) ->
                        let
                            itemCount =
                                if modalTab == CityFileModal then
                                    5

                                else
                                    2
                        in
                        if edges.b then
                            update (ToggleModal NoModal) m1

                        else if modalTab == SimHistoryModal then
                            ( m1, Cmd.none )

                        else if edges.lb || edges.rb then
                            let
                                nextTab =
                                    if modalTab == CityFileModal then
                                        CollabModal

                                    else
                                        CityFileModal
                            in
                            update (ToggleModal nextTab) { m1 | modalCursor = 0 }

                        else if Gamepad.navLeft edges || Gamepad.navUp edges then
                            ( { m1 | modalCursor = modBy itemCount (m1.modalCursor - 1) }, Cmd.none )

                        else if Gamepad.navRight edges || Gamepad.navDown edges then
                            ( { m1 | modalCursor = modBy itemCount (m1.modalCursor + 1) }, Cmd.none )

                        else if edges.a then
                            let
                                idx =
                                    modBy itemCount m1.modalCursor
                            in
                            if modalTab == CityFileModal then
                                case idx of
                                    0 ->
                                        update LoadStarterCity m1

                                    1 ->
                                        update NewEmptyCity m1

                                    2 ->
                                        update ExportMpd m1

                                    3 ->
                                        update ExportJson m1

                                    _ ->
                                        update RequestImportJson m1

                            else if m1.room.role /= LocalSolo then
                                if idx == 0 then
                                    if m1.room.status == Disconnected then
                                        update HostRoom m1

                                    else
                                        update CopyRoomLink m1

                                else
                                    update LeaveRoom m1

                            else if idx == 0 then
                                update HostRoom m1

                            else
                                update JoinRoom m1

                        else
                            ( m1, Cmd.none )


applyLanguageChange : Language -> Model -> ( Model, Cmd Msg )
applyLanguageChange nextLang model =
    let
        langCode =
            case nextLang of
                Fi ->
                    "fi"

                En ->
                    "en"

        nextMenuCityName =
            if model.menuCityNameEdited then
                model.menuCityName

            else
                CityI18n.defaultCityName nextLang

        nextPreview =
            Templates.cityFromPreset nextLang model.menuPreset nextMenuCityName model.menuGridSize

        nextBuilder =
            Maybe.map (Build.setLanguage nextLang) model.builder
    in
    ( { model
        | language = nextLang
        , builder = nextBuilder
        , menuCityName = nextMenuCityName
        , menuPreviewCity = nextPreview
      }
    , GamePorts.storeLanguage langCode
    )


cleanBuilderName : String -> String
cleanBuilderName raw =
    let
        trimmed =
            String.trim raw
    in
    if String.isEmpty trimmed then
        "Rakentaja"

    else
        String.left 24 trimmed


{-| The pinch two finger positions make.
-}
pinchOf : ( Float, Float ) -> ( Float, Float ) -> Pinch
pinchOf ( ax, ay ) ( bx, by ) =
    { distance = sqrt ((ax - bx) ^ 2 + (ay - by) ^ 2)
    , midX = (ax + bx) / 2
    , midY = (ay + by) / 2
    }


{-| The camera after the fingers moved from `before` to `after`: zoomed by how
much they spread (in walk mode, a step forwards or back) and, when orbiting,
panned by how far their midpoint travelled.
-}
pinchCamera : Pinch -> Pinch -> Camera -> Camera
pinchCamera before after camera =
    let
        zoomed =
            if before.distance > 1 && after.distance > 1 then
                Navigation.applyPinchZoom (before.distance / after.distance) camera

            else
                camera
    in
    if camera.navigation == Walk then
        zoomed

    else
        Camera.onPan (after.midX - before.midX) (after.midY - before.midY) zoomed


{-| A finger (or the mouse) leaves the canvas without a click: lifted from a
pinch or cancelled by the browser. One finger left over keeps orbiting from
where it is (never a tap: the gesture was a pinch), two keep pinching.
-}
releaseCanvasPointer : Int -> Model -> Model
releaseCanvasPointer pointerId model =
    if not (Dict.member pointerId model.canvasPointers) then
        model

    else
        let
            pointers =
                Dict.remove pointerId model.canvasPointers
        in
        case Dict.values pointers of
            [ ( x, y ) ] ->
                { model
                    | camera = Camera.onMouseDown x y (Camera.onMouseUp model.camera)
                    , canvasDrag = Orbiting { startX = x, startY = y, travel = 1000, pan = False }
                    , canvasPointers = pointers
                }

            [ a, b ] ->
                { model | canvasDrag = Pinching (pinchOf a b), canvasPointers = pointers }

            [] ->
                { model | camera = Camera.onMouseUp model.camera, canvasDrag = NoCanvasDrag, canvasPointers = pointers }

            _ ->
                { model | canvasPointers = pointers }


{-| The lot a city opens with selected: `lot`, except on a touch screen with no
controller connected, where the lot card would cover a phone's map before the
player has touched anything; a tap selects one, and a controller's D-pad or
`A` / `X` picks the default when there is none.
-}
openingLot : Model -> Maybe LotCoord -> Maybe LotCoord
openingLot model lot =
    if model.coarsePointer && not (Gamepad.isConnected model.gamepad) then
        Nothing

    else
        lot


defaultLotSelection : CityGrid -> Maybe LotCoord
defaultLotSelection city =
    if city.cols > 1 && city.rows > 1 && not (Dict.isEmpty city.lots) then
        Just (LotCoord 1 1)

    else
        Just (LotCoord 0 0)


openEditorWithDocument : LotCoord -> String -> Document -> Model -> ( Model, Cmd Msg )
openEditorWithDocument coord title doc model =
    let
        ( closedSnap, cancelSnapCmd ) =
            Snapshot.close GameSnapshot.effects model.snapshot

        existingRot =
            Dict.get ( coord.row, coord.col ) model.city.lots
                |> Maybe.map .rotation
                |> Maybe.withDefault 0

        rezoningFee =
            if Maybe.map (.rules >> .rezoningFee) (Sim.simState model.city) == Just True then
                Sim.config.rezoningFee

            else
                0

        ( buildModel, buildCmd ) =
            Build.initWithPartCache model.partCache
                { ldrawBase = model.ldrawBase
                , ldrawFallbackBase = model.ldrawFallbackBase
                , supportsPointerEvents = model.supportsPointerEvents
                , language = model.language
                , width = model.viewportWidth
                , height = model.viewportHeight
                }
                coord
                { name = title
                , category = City.Types.Custom
                , templateId = Nothing
                , document = doc
                }
    in
    ( { model
        | viewMode = LotEditorPage
        , snapshot = closedSnap
        , builder =
            Just
                (buildModel
                    |> Build.setMinSceneRadius (Render.citySceneRadius model.city)
                    |> Build.setCamera (Render.lotCameraFromWorld model.city coord existingRot model.camera)
                    |> Build.setXboxConnected (Gamepad.isConnected model.gamepad)
                    |> Build.setSimContext
                        { budget = simBudget model
                        , wasBuilt = Dict.member ( coord.row, coord.col ) model.city.lots
                        , rezoningFee = rezoningFee
                        }
                )
      }
    , Cmd.batch [ Cmd.map BuildMsg buildCmd, Ports.sendLotFocus (Persistence.encodeLotFocus (Just coord)), cancelSnapCmd ]
    )


openEditorForLot : LotCoord -> Model -> ( Model, Cmd Msg )
openEditorForLot coord model =
    let
        ( closedSnap, cancelSnapCmd ) =
            Snapshot.close GameSnapshot.effects model.snapshot

        existing =
            Dict.get ( coord.row, coord.col ) model.city.lots

        existingRot =
            existing
                |> Maybe.map .rotation
                |> Maybe.withDefault 0

        initial =
            case existing of
                Just el ->
                    { name = el.name
                    , category = el.category
                    , templateId = el.templateId
                    , document = Document.parse el.ldrawText
                    }

                Nothing ->
                    { name = CityI18n.lotLabel model.language coord.col coord.row
                    , category = City.Types.Custom
                    , templateId = Nothing
                    , document = Templates.emptyBaseplateDocument 71
                    }

        rezoningFee =
            if Maybe.map (.rules >> .rezoningFee) (Sim.simState model.city) == Just True then
                Sim.config.rezoningFee

            else
                0

        ( buildModel, buildCmd ) =
            Build.initWithPartCache model.partCache
                { ldrawBase = model.ldrawBase
                , ldrawFallbackBase = model.ldrawFallbackBase
                , supportsPointerEvents = model.supportsPointerEvents
                , language = model.language
                , width = model.viewportWidth
                , height = model.viewportHeight
                }
                coord
                initial
    in
    ( { model
        | viewMode = LotEditorPage
        , simMenuOpen = False
        , snapshot = closedSnap
        , builder =
            Just
                (buildModel
                    |> Build.setMinSceneRadius (Render.citySceneRadius model.city)
                    |> Build.setCamera (Render.lotCameraFromWorld model.city coord existingRot model.camera)
                    |> Build.setXboxConnected (Gamepad.isConnected model.gamepad)
                    |> Build.setSimContext
                        { budget = simBudget model
                        , wasBuilt = existing /= Nothing
                        , rezoningFee = rezoningFee
                        }
                )
      }
    , Cmd.batch [ Cmd.map BuildMsg buildCmd, Ports.sendLotFocus (Persistence.encodeLotFocus (Just coord)), cancelSnapCmd ]
    )


applyLocalLotChange : LotCoord -> Maybe LotElement -> Model -> String -> ( Model, Cmd Msg )
applyLocalLotChange coord maybeEl model sfxName =
    case model.city.mode of
        Sim state ->
            if state.rules.bankruptcy && state.bankrupt then
                ( { model | toast = Just ( CityI18n.simBankruptNotice model.language, 4.0 ) }
                , sfxCmd "error"
                )

            else
                let
                    cost =
                        Sim.totalLotChangeCost state (Dict.get ( coord.row, coord.col ) model.city.lots) maybeEl
                in
                case Sim.tryCharge cost state of
                    Sim.Charged charged ->
                        let
                            oldCity =
                                model.city
                        in
                        commitLotChange coord maybeEl { model | city = { oldCity | mode = Sim charged } } sfxName

                    Sim.CannotAfford need ->
                        ( { model | toast = Just ( CityI18n.simCannotAffordNotice model.language need.cost need.funds, 4.0 ) }
                        , sfxCmd "error"
                        )

        Sandbox ->
            commitLotChange coord maybeEl model sfxName


commitLotChange : LotCoord -> Maybe LotElement -> Model -> String -> ( Model, Cmd Msg )
commitLotChange coord maybeEl model sfxName =
    let
        oldCity =
            model.city

        nextLots =
            case maybeEl of
                Just el ->
                    Dict.insert ( coord.row, coord.col ) el oldCity.lots

                Nothing ->
                    Dict.remove ( coord.row, coord.col ) oldCity.lots

        nextCity =
            { oldCity | lots = nextLots, version = oldCity.version + 1 }

        withWarning =
            warnIfOfflineRoom { model | city = nextCity }

        ( persisted, saveCmd ) =
            persistLocalCity withWarning

        ( refreshed, fetchCmd ) =
            refreshCityMeshes persisted

        syncCmd =
            if refreshed.room.role == RoomHost && Sim.isSim refreshed.city then
                Ports.sendCitySnapshot (Persistence.encodeCityValue refreshed.city)

            else if refreshed.room.role /= LocalSolo then
                Ports.sendLotUpdate (Persistence.encodeLotUpdate coord maybeEl)

            else
                Cmd.none
    in
    ( refreshed
    , Cmd.batch [ fetchCmd, saveCmd, syncCmd, sfxCmd sfxName ]
    )


syncFullIfInRoom : Model -> Cmd Msg
syncFullIfInRoom model =
    if model.room.role /= LocalSolo then
        Ports.sendCitySnapshot (Persistence.encodeCityValue model.city)

    else
        Cmd.none


updateHeldKey : Bool -> String -> Model -> ( Model, Cmd Msg )
updateHeldKey down rawKey model =
    let
        hk =
            model.heldKeys

        next =
            case String.toLower rawKey of
                "w" ->
                    { hk | w = down }

                "arrowup" ->
                    { hk | w = down }

                "s" ->
                    { hk | s = down }

                "arrowdown" ->
                    { hk | s = down }

                "a" ->
                    { hk | a = down }

                "arrowleft" ->
                    { hk | a = down }

                "d" ->
                    { hk | d = down }

                "arrowright" ->
                    { hk | d = down }

                _ ->
                    hk
    in
    ( { model | heldKeys = next }, Cmd.none )


slugify : String -> String
slugify raw =
    let
        clean =
            raw
                |> String.trim
                |> String.toLower
                |> String.map
                    (\ch ->
                        if Char.isAlphaNum ch then
                            ch

                        else
                            '-'
                    )
    in
    if String.isEmpty clean then
        "palikkakaupunki"

    else
        clean


view : Model -> Html Msg
view model =
    case ( model.viewMode, model.builder ) of
        ( MainMenuPage, _ ) ->
            MainMenu.view
                { language = model.language
                , audioMuted = model.audioMuted
                , savedCity = model.savedCity
                , previewSource = model.menuPreviewSource
                , previewCity = displayedMenuCity model
                , previewStats = cityStats (displayedMenuCity model)
                , meshes = model.meshes
                , camera = model.menuCamera
                , time = model.time
                , timeZone = model.timeZone
                , quality = effectiveQuality model
                , qualityMode = model.qualityMode
                , renderScale = renderScaleOf model
                , devicePixelRatio = model.devicePixelRatio
                , viewportWidth = model.viewportWidth
                , viewportHeight = model.viewportHeight
                , newCityName = model.menuCityName
                , gridSize = model.menuGridSize
                , preset = model.menuPreset
                , simMode = model.menuSimMode
                , simRules = model.menuSimRules
                , room = model.room
                , roomCodeInput = model.roomCodeInput
                , builderName = model.room.myName
                , baseUrl = model.baseUrl
                , shareCopiedNotice = model.shareCopiedTimer > 0
                , toast = Maybe.map Tuple.first model.toast
                , isFullscreen = model.isFullscreen
                , xboxConnected = Gamepad.isConnected model.gamepad
                , xboxFocus = Just model.menuFocus
                }
                { onSetLanguage = SetLanguage
                , onToggleFullscreen = ToggleFullscreen
                , onToggleMute = ToggleMute
                , onCycleQualityMode = CycleQualityMode
                , onContinueSaved = ContinueSavedCity
                , onCityNameChanged = MenuCityNameChanged
                , onSelectGridSize = MenuPickGridSize
                , onSetSimMode = MenuSetSimMode
                , onSetSimRules = MenuSetSimRules
                , onSelectPreset = MenuPickPreset
                , onSetPreviewSource = MenuSetPreviewSource
                , onStartNewCity = StartNewCity
                , onImportJson = RequestImportJson
                , onBuilderNameChanged = BuilderNameChanged
                , onHostRoom = MenuHostRoom
                , onRoomCodeChanged = RoomCodeInput
                , onJoinRoom = JoinRoom
                , onCopyRoomLink = CopyRoomLink
                , onEnterRoomCity = EnterRoomCity
                , onLeaveRoom = LeaveRoom
                , onMouseDown = MenuCanvasMouseDown
                , onMouseMove = MenuCanvasMouseMove
                , onMouseUp = MenuCanvasMouseUp
                , onWheel = MenuCanvasWheel
                }

        ( LotEditorPage, Just build ) ->
            let
                lotRotation =
                    Dict.get ( build.coord.row, build.coord.col ) model.city.lots
                        |> Maybe.map .rotation
                        |> Maybe.withDefault 0

                cityBackdrop builderCam aspect =
                    let
                        w =
                            max 1 build.width

                        h =
                            max 1 (round (toFloat w / max 0.1 aspect))
                    in
                    Render.buildCityEntities
                        { city = model.city
                        , meshes = model.meshes
                        , camera = Render.worldCameraForLot model.city build.coord lotRotation builderCam
                        , selectedLot = Nothing
                        , hoveredLot = Nothing
                        , excludeLot = Just build.coord
                        , peers = model.room.peers
                        , mySlot = model.room.mySlot
                        , warnLots = []
                        , overlay = model.simOverlay
                        , time = model.time
                        , width = w
                        , height = h
                        , quality = effectiveQuality model
                        , renderScale = renderScaleOf model
                        }
            in
            div [ Attr.class "fixed inset-0" ]
                [ Html.map BuildMsg
                    (Build.viewWithBackdrop cityBackdrop
                        (Build.setXboxConnected (Gamepad.isConnected model.gamepad) build)
                    )
                ]

        _ ->
            CityView.viewCity
                { city = model.city
                , stats = cityStats model.city
                , meshes = model.meshes
                , camera = model.camera
                , selectedLot = model.selectedLot
                , hoveredLot = model.hoveredLot
                , clipboard = model.clipboard
                , showLotTemplates = model.showLotTemplates
                , room = model.room
                , roomCodeInput = model.roomCodeInput
                , openModal = model.openModal
                , toast = Maybe.map Tuple.first model.toast
                , audioMuted = model.audioMuted
                , language = model.language
                , baseUrl = model.baseUrl
                , time = model.time
                , width = model.viewportWidth
                , height = model.viewportHeight
                , quality = effectiveQuality model
                , renderScale = renderScaleOf model
                , devicePixelRatio = model.devicePixelRatio
                , xboxConnected = Gamepad.isConnected model.gamepad
                , templateCursor = model.templateCursor
                , modalCursor = model.modalCursor
                , simOverlay = model.simOverlay
                , simMenuOpen = model.simMenuOpen
                , snapshot = model.snapshot
                , actions =
                    { onOpenMainMenu = ReturnToMainMenu
                    , onCityNameChanged = CityNameChanged
                    , onResizeGrid = ResizeGrid
                    , onPointerDown = CanvasPointerDown
                    , onPointerMove = CanvasPointerMove
                    , onPointerUp = CanvasPointerUp
                    , onPointerCancel = CanvasPointerCancel
                    , onDoubleClick = CanvasDoubleClick
                    , onWheel = CanvasWheel
                    , onGlobePress = GlobePress
                    , onGlobeMove = GlobeMove
                    , onGlobeRelease = GlobeRelease
                    , onGlobeZoom = GlobeZoom
                    , onGlobeZoomDone = GlobeZoomDone
                    , onGlobeReset = GlobeReset
                    , onSetCameraMode = SetCameraMode
                    , onEditSelectedLot = EditSelectedLot
                    , onRotateSelectedLot = RotateSelectedLot
                    , onCopySelectedLot = CopySelectedLot
                    , onPasteSelectedLot = PasteSelectedLot
                    , onClearSelectedLot = ClearSelectedLot
                    , onStampTemplate = StampTemplate
                    , onToggleLotTemplates = ToggleLotTemplates
                    , onDeselectLot = DeselectLot
                    , onToggleModal = ToggleModal
                    , onHostRoom = HostRoom
                    , onJoinRoom = JoinRoom
                    , onLeaveRoom = LeaveRoom
                    , onRoomCodeInput = RoomCodeInput
                    , onCopyRoomLink = CopyRoomLink
                    , onLoadStarterCity = LoadStarterCity
                    , onNewEmptyCity = NewEmptyCity
                    , onExportMpd = ExportMpd
                    , onExportJson = ExportJson
                    , onImportJson = RequestImportJson
                    , onToggleLanguage = ToggleLanguage
                    , onToggleMute = ToggleMute
                    , onNoOp = CityViewNoOp
                    , onSetSimSpeed = SetSimSpeed
                    , onCycleSimOverlay = CycleSimOverlay
                    , onTakeSimLoan = TakeSimLoan
                    , onToggleSimMenu = ToggleSimMenu
                    , onOpenSnapshot = OpenCitySnapshot
                    , onSnapshotMsg = CitySnapshotMsg
                    }
                }


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ GamePorts.viewportResized ViewportResized
        , GamePorts.hashChanged HashChanged
        , GamePorts.gamepadState GamepadUpdated
        , GamePorts.fullscreenChanged FullscreenChanged
        , GamePorts.qualityLoaded QualityLoaded
        , GamePorts.qualityModeLoaded QualityModeLoaded
        , GamePorts.qualityStepDown QualityStepDown
        , GamePorts.qrCodeScanned QrCodeScanned
        , GamePorts.qrScannerError QrScannerError
        , Browser.Events.onAnimationFrameDelta AnimationTick
        , Ports.cityRoomStateChanged RoomStateChanged
        , Ports.cityRemoteSnapshot RemoteSnapshotReceived
        , Ports.cityRemoteLotUpdated RemoteLotUpdated
        , Ports.cityRoomError RoomError
        , Ports.cityJsonImported JsonImported
        , GameSnapshot.subscriptions CitySnapshotMsg model.snapshot
        , case ( model.viewMode, model.builder ) of
            ( LotEditorPage, Just build ) ->
                Sub.map BuildMsg (Build.subscriptions build)

            ( CityPage, _ ) ->
                Sub.batch
                    [ Browser.Events.onKeyDown nonInputKeyDownDecoder
                    , Browser.Events.onKeyUp (Decode.field "key" Decode.string |> Decode.map KeyUp)
                    ]

            ( MainMenuPage, _ ) ->
                if model.menuDragging then
                    Browser.Events.onMouseUp (Decode.succeed MenuCanvasMouseUp)

                else
                    Sub.none

            _ ->
                Sub.none
        ]


nonInputKeyDownDecoder : Decode.Decoder Msg
nonInputKeyDownDecoder =
    Decode.oneOf [ Decode.at [ "target", "tagName" ] Decode.string, Decode.succeed "" ]
        |> Decode.andThen
            (\tag ->
                if List.member (String.toUpper tag) [ "INPUT", "TEXTAREA", "SELECT" ] then
                    Decode.fail "Ignoring key inside form input"

                else
                    Decode.field "key" Decode.string |> Decode.map KeyDown
            )
