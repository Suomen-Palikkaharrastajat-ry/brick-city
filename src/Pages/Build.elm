module Pages.Build exposing
    ( BuilderTab(..)
    , Model
    , Msg(..)
    , Outcome(..)
    , StepSize
    , camera
    , document
    , handleGamepad
    , init
    , initWithPartCache
    , resize
    , setBudget
    , setCamera
    , setLanguage
    , setMinSceneRadius
    , setSimContext
    , setXboxConnected
    , subscriptions
    , tickGamepad
    , update
    , view
    , viewWithBackdrop
    )

{-| 3D Microscale 8x8 Element Editor (`Pages.Build`) for Brick City.

Wraps `Studio.Core` with:

  - An 8x8 stud boundary drafting table and max-height `32` plates (`256` LDU)
    visual guide (`City.LotGuide`), turning amber near ceiling and red on
    violations.
  - Strict enforcement of `-80..80` LDU X/Z bounds and `<= 32` plates height
    both interactively on edits and on save (`City.Bounds`).
  - Anchored 8x8 baseplate (`41539.dat`) that can be recolored freely while
    locked in place (with an optional unlock toggle).
  - Organized tabbed bottom dock with drawers for Microscale Bricks,
    Plates/Tiles, SNOT/Slopes, and Starter Templates, plus inline search and
    16 architectural & trans-glass colours.
  - Xbox controller support with held `Left Stick` / `D-Pad` auto-repeat, a
    row-aware template cursor that scrolls into view, and `LT` / `RT` zoom
    when nothing is selected (`Game.BuilderPad`).
  - Instant Undo/Redo and `Studio.Health` Tidy Up actions accessible right in
    the dock toolbar without cluttering the 3D canvas, plus clean Import/Share
    and Lot Limits modal overlays.

-}

import Browser.Events
import City.Bounds as Bounds
import City.Economy as Economy
import City.Editor as Editor exposing (PartCategory, PartDrawer(..), PartEntry, Swatch)
import City.I18n as T
import City.Ingest as Ingest
import City.LotGuide as LotGuide
import City.QrShare as QrShare
import City.Templates as Templates exposing (Template)
import City.Types exposing (ElementCategory(..), LotCoord)
import DesignTokens.Colors as Brand
import Dict exposing (Dict)
import FeatherIcons
import Game.BuildLoad as BuildLoad
import Game.BuilderCamera as BuilderCamera
import Game.BuilderHealth as BuilderHealth
import Game.BuilderLayout as BuilderLayout
import Game.BuilderPad as BuilderPad exposing (GamepadRepeat, RepeatDir(..), RepeatSource(..), YButtonState)
import Game.BuilderToolbar as BuilderToolbar
import Game.Gamepad as Gamepad
import Game.Modal as Modal
import Game.MoveMode as MoveMode
import Game.Ports as GamePorts
import Game.QrShare as SharedQr
import Game.Snapshot as GameSnapshot
import Game.XboxHints as XboxHints exposing (Button(..))
import Html exposing (Html, button, div, h3, input, p, span, text)
import Html.Attributes as Attr
import Html.Events exposing (onClick, onInput)
import I18n exposing (Language(..))
import Json.Decode as Decode
import Json.Encode as Encode
import LDraw.Colors as Colors
import LDraw.Document as Document exposing (Document)
import LDraw.Resolve as Resolve exposing (PartCache)
import Ports
import Render.Camera as Camera exposing (Camera)
import Set exposing (Set)
import Studio.Core as Core
import Studio.Health as Health
import Studio.Shortcuts as StudioShortcuts exposing (TurnDirection(..))
import Studio.Snapshot as Snapshot
import Studio.Step as Step exposing (StepSize(..))
import Task
import Time
import UI.Button as Button
import UI.Icon as Icon
import UI.PartCard as PartCard
import Viewport
import WebGL


{-| Organized drawer and overlay tabs in the 8x8 Element Editor.
-}
type BuilderTab
    = BricksTab
    | PlatesTilesTab
    | SnotSlopesTab
    | TemplatesTab
    | ImportBuildTab
    | LimitsTab


{-| State of the 8x8 Element Editor.
-}
type alias Model =
    { studio : Core.Model
    , coord : LotCoord
    , elementName : String
    , elementCategory : ElementCategory
    , templateId : Maybe String
    , baseLocked : Bool
    , colour : Int
    , language : Language
    , width : Int
    , height : Int
    , thumbnails : Dict String String
    , notice : Maybe String
    , activeTab : BuilderTab
    , lastPartTab : BuilderTab
    , catalogSearchOpen : Bool
    , catalogFilter : String
    , pasteText : String
    , pasteError : Maybe String
    , activePart : String
    , recentParts : List String
    , tidyFixes : List Health.Fix
    , originalDocument : Document
    , originalCategory : ElementCategory
    , wasBuilt : Bool
    , rezoningFee : Int
    , budget : Maybe Int
    , measuredBounds : Bounds.DocumentBounds
    , hasBoundsViolation : Bool
    , xboxConnected : Bool
    , stepSize : StepSize
    , moveMode : Maybe (Set Int)
    , lastTap : Maybe MoveMode.LastTap
    , cameraGlobe : BuilderCamera.State
    , yButton : YButtonState
    , drawerCursor : Int
    , gamepadRepeat : Maybe GamepadRepeat
    , snapshot : Snapshot.Model
    }


{-| Step size used when nudging bricks with gamepad directions.
-}
type alias StepSize =
    MoveMode.StepSize


{-| Messages handled by the Element Editor.
-}
type Msg
    = StudioMsg Core.Msg
    | PickColour Int
    | AddPart String
    | Turn TurnDirection
    | Raise
    | Lower
    | DeleteSelected
    | CopySelected
    | PasteSelected
    | Undo
    | Redo
    | TidyUp
    | FitView
    | Finish
    | Cancel
    | ThumbnailLoaded { file : String, color : Int, url : String }
    | SelectTab BuilderTab
    | CloseOverlayTab
    | ToggleSearch
    | ApplyTemplate Template
    | ToggleBaseLock
    | NameChanged String
    | CategoryChanged ElementCategory
    | PasteTextChanged String
    | SubmitPaste
    | PasteFromClipboard
    | ClipboardPasted String
    | ClipboardFailed String
    | OpenQrScanner
    | ScannedCode String
    | ScannerFailed String
    | UploadLdrawFile
    | CopyBuildLink
    | CatalogFilterChanged String
    | CanvasTapped
    | TapTimed Time.Posix
    | OpenMoveMode
    | CloseMoveMode
    | SetStepSize StepSize
    | MoveSelected StudioShortcuts.NudgeDirection
    | ToggleCameraGlobe
    | CloseCameraGlobe
    | GlobePress ( Float, Float )
    | GlobeMove ( Float, Float )
    | GlobeRelease
    | GlobeZoom Float
    | GlobeZoomDone
    | FileContentReceived String
    | FileLoadError String
    | OpenSnapshot
    | SnapshotMsg Snapshot.Msg
    | NoOp


{-| Outcome returned to `Main` after an editor update.
-}
type Outcome
    = Stay
    | Cancelled
    | Saved
        { coord : LotCoord
        , name : String
        , category : ElementCategory
        , templateId : Maybe String
        , document : Document
        , heightPlates : Int
        , partCount : Int
        }


{-| Initialize the Element Editor for a specific lot coordinate and LDraw
document.
-}
init :
    { ldrawBase : String
    , ldrawFallbackBase : String
    , supportsPointerEvents : Bool
    , language : Language
    , width : Int
    , height : Int
    }
    -> LotCoord
    -> { name : String, category : ElementCategory, templateId : Maybe String, document : Document }
    -> ( Model, Cmd Msg )
init =
    initWithPartCache Resolve.initCache


{-| Initialize the Element Editor pre-seeded with `hostPartCache` so bricks
already fetched by the City View render immediately without redundant fetches.
-}
initWithPartCache :
    PartCache
    ->
        { ldrawBase : String
        , ldrawFallbackBase : String
        , supportsPointerEvents : Bool
        , language : Language
        , width : Int
        , height : Int
        }
    -> LotCoord
    -> { name : String, category : ElementCategory, templateId : Maybe String, document : Document }
    -> ( Model, Cmd Msg )
initWithPartCache hostPartCache config coord initial =
    let
        ( studio, studioCmd ) =
            Core.initWithPartCache hostPartCache
                { ldrawBase = config.ldrawBase
                , ldrawFallbackBase = config.ldrawFallbackBase
                , defaultModelUrl = ""
                , initialHash = ""
                , supportsPointerEvents = config.supportsPointerEvents
                , document = initial.document
                , gridStep = Just 20
                , rotateStep = Just 90
                , snapDistance = Just 24.0
                , collisionMode = Nothing
                }
                |> Tuple.mapFirst
                    (Core.setGizmoStyle Core.NoGizmo
                        >> Core.setDragMode (Core.DragPartsOrPan Core.OneFingerPans)
                        >> Core.setTwoFingerOrbits True
                        >> Core.setGlueEditable False
                        >> Core.setNudgeSteps { horizontal = 20, vertical = 8 }
                    )

        ( fittedStudio, fitCmd ) =
            Core.fitView studio

        initialMeasure =
            measureBounds initial.document

        model =
            { studio = fittedStudio
            , coord = coord
            , elementName = initial.name
            , elementCategory = initial.category
            , templateId = initial.templateId
            , baseLocked = Editor.baseplateIntact initial.document
            , colour = Editor.defaultColour
            , language = config.language
            , width = config.width
            , height = config.height
            , thumbnails = Dict.empty
            , notice = Nothing
            , activeTab = BricksTab
            , lastPartTab = BricksTab
            , catalogSearchOpen = False
            , catalogFilter = ""
            , pasteText = ""
            , pasteError = Nothing
            , activePart = "3005.dat"
            , recentParts = initialRecentParts
            , tidyFixes = computeTidyFixes fittedStudio
            , originalDocument = initial.document
            , originalCategory = initial.category
            , wasBuilt = False
            , rezoningFee = 0
            , budget = Nothing
            , measuredBounds = initialMeasure.measuredBounds
            , hasBoundsViolation = initialMeasure.hasBoundsViolation
            , xboxConnected = False
            , stepSize = Stud
            , moveMode = Nothing
            , lastTap = Nothing
            , cameraGlobe = BuilderCamera.init
            , yButton = BuilderPad.yIdle
            , drawerCursor = 0
            , gamepadRepeat = Nothing
            , snapshot = Snapshot.init
            }

        ( sized, sizeCmd ) =
            resize config.width config.height model
    in
    ( sized
    , Cmd.batch [ Cmd.map StudioMsg studioCmd, Cmd.map StudioMsg fitCmd, sizeCmd, requestThumbnails sized ]
    )


initialRecentParts : List String
initialRecentParts =
    [ "3005.dat", "3004.dat", "3024.dat", "3070b.dat", "54200.dat", "85984.dat", "4589.dat" ]


paletteSize : Int
paletteSize =
    7


{-| Current edited LDraw document.
-}
document : Model -> Document
document model =
    Core.getDocument model.studio


{-| Resize the 3D studio viewport on window size changes.
-}
resize : Int -> Int -> Model -> ( Model, Cmd Msg )
resize width height model =
    let
        sized =
            { model | width = width, height = height }
    in
    runCoreUnchecked (Core.update (Core.ViewportMsg (Viewport.WindowResize width (canvasHeight sized)))) sized


{-| Update editor UI language.
-}
setLanguage : Language -> Model -> Model
setLanguage language model =
    { model | language = language }


commitRecent : Model -> Model
commitRecent model =
    { model
        | recentParts =
            (model.activePart :: List.filter (\f -> f /= model.activePart) model.recentParts)
                |> List.take paletteSize
    }


isPartDrawerTab : BuilderTab -> Bool
isPartDrawerTab tab =
    case tab of
        BricksTab ->
            True

        PlatesTilesTab ->
            True

        SnotSlopesTab ->
            True

        _ ->
            False


setTab : BuilderTab -> Model -> Model
setTab tab model =
    let
        nextLastPartTab =
            if isPartDrawerTab tab then
                tab

            else if isPartDrawerTab model.activeTab then
                model.activeTab

            else
                model.lastPartTab
    in
    { model
        | activeTab = tab
        , lastPartTab = nextLastPartTab
        , notice = Nothing
    }


toggleTab : BuilderTab -> Model -> Model
toggleTab tab model =
    if isPartDrawerTab tab then
        setTab tab model

    else if model.activeTab == tab then
        setTab model.lastPartTab model

    else
        setTab tab model


baseplateIds : Document -> Set Int
baseplateIds doc =
    Document.mainPlacements doc
        |> List.filter Editor.isBaseplatePlacement
        |> List.map .id
        |> Set.fromList


computeTidyFixes : Core.Model -> List Health.Fix
computeTidyFixes studio =
    let
        doc =
            Core.getDocument studio

        cache =
            studio.viewport.partCache

        glued =
            baseplateIds doc
    in
    Health.plan cache doc glued (Health.check cache doc glued)


measureBounds : Document -> { measuredBounds : Bounds.DocumentBounds, hasBoundsViolation : Bool }
measureBounds doc =
    let
        measured =
            Bounds.documentBounds doc

        violating =
            Bounds.violatingPlacementIds doc
    in
    { measuredBounds = measured
    , hasBoundsViolation = not (Set.isEmpty violating) || not (Bounds.isDocumentValid doc)
    }


withMeasuredBounds : Model -> Model
withMeasuredBounds model =
    let
        nextMeasure =
            measureBounds (Core.getDocument model.studio)
    in
    { model
        | measuredBounds = nextMeasure.measuredBounds
        , hasBoundsViolation = nextMeasure.hasBoundsViolation
    }


withTidy : Model -> Model
withTidy model =
    let
        nextMeasure =
            measureBounds (Core.getDocument model.studio)
    in
    { model
        | tidyFixes = computeTidyFixes model.studio
        , measuredBounds = nextMeasure.measuredBounds
        , hasBoundsViolation = nextMeasure.hasBoundsViolation
    }


{-| Update editor state.
-}
update : Msg -> Model -> ( Model, Cmd Msg, Outcome )
update msg model =
    let
        shouldCommit =
            case msg of
                AddPart file ->
                    file /= model.activePart

                PickColour _ ->
                    True

                Turn _ ->
                    True

                Raise ->
                    True

                Lower ->
                    True

                DeleteSelected ->
                    True

                SelectTab _ ->
                    True

                _ ->
                    False

        prepared =
            if shouldCommit then
                commitRecent model

            else
                model

        ( nextRaw, cmd, outcome ) =
            updateModel msg prepared

        next =
            keepMoveMode prepared nextRaw
    in
    if canvasHeight next /= canvasHeight model then
        let
            ( resized, resizeCmd ) =
                runCoreUnchecked (Core.update (Core.ViewportMsg (Viewport.WindowResize next.width (canvasHeight next)))) next
        in
        ( resized, Cmd.batch [ cmd, resizeCmd ], outcome )

    else
        ( next, cmd, outcome )


updateModel : Msg -> Model -> ( Model, Cmd Msg, Outcome )
updateModel msg model =
    let
        stay ( m, c ) =
            ( m, c, Stay )

        sfx kind =
            Ports.playSfx (Encode.object [ ( "type", Encode.string kind ) ])
    in
    case msg of
        StudioMsg studioMsg ->
            if Snapshot.isStudioCloseKey model.snapshot studioMsg then
                let
                    ( closedSnap, cancelCmd ) =
                        Snapshot.close GameSnapshot.effects model.snapshot
                in
                ( { model | snapshot = closedSnap }, cancelCmd, Stay )

            else
                case Snapshot.routeStudioMsg model.snapshot studioMsg model.studio of
                    Just ( nextStudio, studioCmd ) ->
                        ( { model | studio = nextStudio }, Cmd.map StudioMsg studioCmd, Stay )

                    Nothing ->
                        let
                            wasDragging =
                                Core.isDragging model.studio

                            beforeDoc =
                                Core.getDocument model.studio

                            beforeCacheCount =
                                Dict.size model.studio.viewport.partCache

                            ( next, cmd, events ) =
                                runCoreEvents (Core.update studioMsg) model

                            afterDoc =
                                Core.getDocument next.studio

                            afterCacheCount =
                                Dict.size next.studio.viewport.partCache

                            needsBoundsRefresh =
                                afterDoc /= beforeDoc

                            needsTidyRefresh =
                                not (Core.isDragging next.studio)
                                    && (needsBoundsRefresh || wasDragging || afterCacheCount /= beforeCacheCount)

                            refreshed =
                                if needsTidyRefresh then
                                    withTidy next

                                else if needsBoundsRefresh then
                                    withMeasuredBounds next

                                else
                                    next
                        in
                        if List.any isDoubleClick events then
                            ( openMoveMode refreshed, cmd, Stay )

                        else if List.any isTap events then
                            ( refreshed, Cmd.batch [ cmd, Task.perform TapTimed Time.now ], Stay )

                        else
                            ( refreshed, cmd, Stay )

        PickColour code ->
            let
                picked =
                    { model | colour = code, notice = Nothing }
            in
            if Core.hasSelection model.studio && baseSelected model then
                let
                    nextDoc =
                        Editor.recolorBaseplate code (Core.getDocument model.studio)

                    ( nextStudio, cmd, events ) =
                        Core.resetDocument nextDoc picked.studio
                in
                ( withTidy { picked | studio = nextStudio }
                , Cmd.batch (Cmd.map StudioMsg cmd :: requestThumbnails picked :: sfx "snap" :: List.map eventCmd events)
                , Stay
                )

            else if Core.hasSelection model.studio then
                let
                    ( next, cmd ) =
                        runCore (Core.recolorSelection code) picked
                in
                ( withTidy next, Cmd.batch [ cmd, requestThumbnails next, sfx "snap" ], Stay )

            else
                ( picked, requestThumbnails picked, Stay )

        AddPart file ->
            let
                doc =
                    Core.getDocument model.studio

                matrix =
                    Editor.dropMatrixInCache model.studio.viewport.partCache doc model.studio.selection file

                closed =
                    { model | activePart = file, notice = Nothing }
                        |> (\m ->
                                if isPartDrawerTab m.activeTab then
                                    m

                                else
                                    setTab m.lastPartTab m
                           )

                ( next, cmd ) =
                    runCore (Core.addPartAt file model.colour matrix) closed
            in
            ( withTidy next, Cmd.batch [ cmd, sfx "snap" ], Stay )

        Turn direction ->
            let
                ( next, cmd ) =
                    runCore (Core.turnSelected direction) model
            in
            ( withTidy next, Cmd.batch [ cmd, sfx "rotate" ], Stay )

        Raise ->
            let
                ( next, cmd ) =
                    runCore Core.raiseSelected model
            in
            ( withTidy next, cmd, Stay )

        Lower ->
            let
                ( next, cmd ) =
                    runCore Core.lowerSelected model
            in
            ( withTidy next, cmd, Stay )

        CopySelected ->
            stay (runCoreUnchecked (\s -> ( Core.copySelection s, Cmd.none, [] )) model)

        PasteSelected ->
            let
                ( next, cmd ) =
                    runCore Core.pasteClipboard model
            in
            ( withTidy next, cmd, Stay )

        DeleteSelected ->
            if baseSelected model then
                ( { model | notice = Just (T.editorKeepBaseText model.language) }, sfx "error", Stay )

            else
                let
                    ( next, cmd ) =
                        runCore Core.deleteSelection model
                in
                ( withTidy next, Cmd.batch [ cmd, sfx "delete" ], Stay )

        Undo ->
            let
                ( next, cmd ) =
                    runCoreUnchecked Core.undo model
            in
            ( withTidy { next | baseLocked = Editor.baseplateIntact (Core.getDocument next.studio) }
            , cmd
            , Stay
            )

        Redo ->
            let
                ( next, cmd ) =
                    runCoreUnchecked Core.redo model
            in
            ( withTidy { next | baseLocked = Editor.baseplateIntact (Core.getDocument next.studio) }
            , cmd
            , Stay
            )

        TidyUp ->
            if List.isEmpty model.tidyFixes then
                ( { model | notice = Just (T.tidyUpCleanLabel model.language) }, Cmd.none, Stay )

            else
                let
                    tryApply fixes =
                        let
                            ( nextStudio, cmd, events ) =
                                Core.applyFixes fixes model.studio

                            nextDoc =
                                Core.getDocument nextStudio
                        in
                        case Bounds.validateDocument nextDoc of
                            Ok _ ->
                                Just { studio = nextStudio, cmd = cmd, events = events, count = List.length fixes }

                            Err _ ->
                                Nothing

                    snapFixes =
                        List.filter (\f -> f.reason == Health.SnapToStud) model.tidyFixes

                    chosen =
                        case tryApply model.tidyFixes of
                            Just res ->
                                Just res

                            Nothing ->
                                if List.isEmpty snapFixes then
                                    Nothing

                                else
                                    tryApply snapFixes
                in
                case chosen of
                    Just res ->
                        ( withTidy
                            { model
                                | studio = res.studio
                                , notice = Just (T.tidyUpDoneNotice model.language res.count)
                            }
                        , Cmd.batch (Cmd.map StudioMsg res.cmd :: sfx "snap" :: List.map eventCmd res.events)
                        , Stay
                        )

                    Nothing ->
                        ( { model | notice = Just (T.tidyUpBoundsError model.language) }
                        , sfx "error"
                        , Stay
                        )

        FitView ->
            let
                ( studio, cmd ) =
                    Core.fitView model.studio
            in
            ( { model | studio = studio, cameraGlobe = BuilderCamera.reset model.cameraGlobe }, Cmd.map StudioMsg cmd, Stay )

        Finish ->
            let
                doc =
                    Core.getDocument model.studio
            in
            case ( Bounds.validateDocument doc, overBudget model ) of
                ( Ok _, Just missing ) ->
                    ( { model | notice = Just (T.simOverBudgetNotice model.language missing) }, sfx "error", Stay )

                ( Ok { heightPlates, partCount }, Nothing ) ->
                    let
                        ( closedSnap, cancelSnapCmd ) =
                            Snapshot.close GameSnapshot.effects model.snapshot
                    in
                    ( { model | snapshot = closedSnap }
                    , Cmd.batch [ sfx "save", cancelSnapCmd ]
                    , Saved
                        { coord = model.coord
                        , name =
                            if String.isEmpty (String.trim model.elementName) then
                                "8×8 Lot"

                            else
                                String.trim model.elementName
                        , category = model.elementCategory
                        , templateId = model.templateId
                        , document = doc
                        , heightPlates = heightPlates
                        , partCount = partCount
                        }
                    )

                ( Err (issue :: _), _ ) ->
                    ( { model | notice = Just (T.boundsIssueText model.language issue) }, sfx "error", Stay )

                ( Err [], _ ) ->
                    ( model, Cmd.none, Stay )

        Cancel ->
            let
                ( closedSnap, cancelSnapCmd ) =
                    Snapshot.close GameSnapshot.effects model.snapshot
            in
            ( { model | snapshot = closedSnap }, cancelSnapCmd, Cancelled )

        ThumbnailLoaded thumb ->
            ( { model | thumbnails = Dict.insert (PartCard.thumbnailKey thumb.file thumb.color) thumb.url model.thumbnails }
            , Cmd.none
            , Stay
            )

        SelectTab tab ->
            ( toggleTab tab model, Cmd.none, Stay )

        CloseOverlayTab ->
            ( setTab model.lastPartTab model, Cmd.none, Stay )

        ToggleSearch ->
            let
                nextOpen =
                    not model.catalogSearchOpen
            in
            ( { model
                | catalogSearchOpen = nextOpen
                , catalogFilter =
                    if nextOpen then
                        model.catalogFilter

                    else
                        ""
              }
            , Cmd.none
            , Stay
            )

        ApplyTemplate tmpl ->
            let
                doc =
                    tmpl.document

                ( nextStudio, resetCmd, events ) =
                    Core.resetDocument doc model.studio

                ( fittedStudio, fitCmd ) =
                    Core.fitView nextStudio

                tmplName =
                    case model.language of
                        En ->
                            tmpl.nameEn

                        Fi ->
                            tmpl.nameFi

                closed =
                    setTab model.lastPartTab model
            in
            ( withTidy
                { closed
                    | studio = fittedStudio
                    , elementName = tmplName
                    , elementCategory = tmpl.category
                    , templateId = Just tmpl.id
                    , baseLocked = Editor.baseplateIntact doc
                }
            , Cmd.batch (Cmd.map StudioMsg resetCmd :: Cmd.map StudioMsg fitCmd :: sfx "template" :: List.map eventCmd events)
            , Stay
            )

        ToggleBaseLock ->
            ( { model | baseLocked = not model.baseLocked, notice = Nothing }, Cmd.none, Stay )

        NameChanged nextName ->
            ( { model | elementName = nextName }, Cmd.none, Stay )

        CategoryChanged category ->
            ( { model | elementCategory = category }, Cmd.none, Stay )

        PasteTextChanged textVal ->
            ( { model | pasteText = textVal, pasteError = Nothing }, Cmd.none, Stay )

        SubmitPaste ->
            loadImportedInput model.pasteText model

        PasteFromClipboard ->
            ( model, GamePorts.readClipboard (), Stay )

        ClipboardPasted raw ->
            if String.isEmpty (String.trim raw) then
                ( { model | pasteError = Just (BuildLoad.clipboardEmptyMessage model.language) }, Cmd.none, Stay )

            else
                loadImportedInput raw { model | pasteText = raw }

        ClipboardFailed reason ->
            ( { model | pasteError = Just (BuildLoad.clipboardErrorMessage model.language reason) }, Cmd.none, Stay )

        OpenQrScanner ->
            ( model, GamePorts.openQrScanner (), Stay )

        ScannedCode raw ->
            case QrShare.parseScanned raw of
                Ok hash ->
                    loadImportedInput hash { model | pasteText = hash }

                Err reason ->
                    let
                        err =
                            qrRejectionMessage model.language reason
                    in
                    ( { model | pasteError = Just err, notice = Just err }, sfx "error", Stay )

        ScannerFailed err ->
            ( { model | pasteError = Just err, notice = Just err }, sfx "error", Stay )

        UploadLdrawFile ->
            ( model, GamePorts.requestFileUpload (), Stay )

        CopyBuildLink ->
            let
                link =
                    Ingest.encodeElementLink (Core.getDocument model.studio)
            in
            ( { model | notice = Just (T.tr model.language "Build link copied!" "Rakennuslinkki kopioitu!") }
            , GamePorts.copyShareUrl link
            , Stay
            )

        CatalogFilterChanged q ->
            ( { model | catalogFilter = q }, Cmd.none, Stay )

        CanvasTapped ->
            ( { model | notice = Nothing }, Cmd.none, Stay )

        TapTimed posix ->
            let
                res =
                    MoveMode.recordTap (isLockedBase model) model.studio (Time.posixToMillis posix) model.lastTap
            in
            case res.opened of
                Just selection ->
                    ( { model | lastTap = res.lastTap, moveMode = Just selection, notice = Nothing }, Cmd.none, Stay )

                Nothing ->
                    ( { model | lastTap = res.lastTap }, Cmd.none, Stay )

        OpenMoveMode ->
            ( openMoveMode model, Cmd.none, Stay )

        CloseMoveMode ->
            ( { model | moveMode = Nothing }, Cmd.none, Stay )

        SetStepSize size ->
            if model.moveMode /= Nothing then
                ( { model | stepSize = size, studio = Core.setFineMove (size == Bit) model.studio }, Cmd.none, Stay )

            else
                ( model, Cmd.none, Stay )

        MoveSelected direction ->
            if model.moveMode /= Nothing && canMove model then
                let
                    beforeDoc =
                        Core.getDocument model.studio

                    ( moved, cmd ) =
                        runCore (MoveMode.withoutLockedBase (isLockedBase model) (MoveMode.moveSelected model.stepSize direction)) model

                    afterDoc =
                        Core.getDocument moved.studio
                in
                ( if afterDoc /= beforeDoc then
                    withTidy moved

                  else
                    moved
                , cmd
                , Stay
                )

            else
                ( model, Cmd.none, Stay )

        ToggleCameraGlobe ->
            ( { model | cameraGlobe = BuilderCamera.toggle model.cameraGlobe }, Cmd.none, Stay )

        CloseCameraGlobe ->
            ( { model | cameraGlobe = BuilderCamera.close model.cameraGlobe }, Cmd.none, Stay )

        GlobePress point ->
            ( { model | cameraGlobe = BuilderCamera.startDrag model.studio.viewport.camera point model.cameraGlobe }, Cmd.none, Stay )

        GlobeMove point ->
            let
                ( orbit, nextGlobe ) =
                    BuilderCamera.moveDrag point model.cameraGlobe
            in
            case orbit of
                Just ( dAz, dEl ) ->
                    ( { model | cameraGlobe = nextGlobe, studio = Core.orbitCamera dAz dEl 0 model.studio }, Cmd.none, Stay )

                Nothing ->
                    ( { model | cameraGlobe = nextGlobe }, Cmd.none, Stay )

        GlobeRelease ->
            let
                ( orbit, nextGlobe ) =
                    BuilderCamera.releaseDrag model.studio.viewport.camera model.cameraGlobe
            in
            case orbit of
                Just ( dAz, dEl ) ->
                    ( { model | cameraGlobe = nextGlobe, studio = Core.orbitCamera dAz dEl 0 model.studio }, Cmd.none, Stay )

                Nothing ->
                    ( { model | cameraGlobe = nextGlobe }, Cmd.none, Stay )

        GlobeZoom level ->
            let
                delta =
                    BuilderCamera.zoom model.studio.viewport.camera level

                ( next, cmd ) =
                    runCoreUnchecked (Core.update (Core.ViewportMsg (Viewport.Wheel delta))) model
            in
            ( next, cmd, Stay )

        GlobeZoomDone ->
            ( model, Cmd.none, Stay )

        FileContentReceived raw ->
            loadImportedInput raw model

        FileLoadError err ->
            ( { model | pasteError = Just err, notice = Just err }, sfx "error", Stay )

        OpenSnapshot ->
            let
                closed =
                    setTab model.lastPartTab model
            in
            ( { closed
                | snapshot = Snapshot.open { filename = slugifyFilename model.elementName ++ "-render.png" }
                , cameraGlobe = BuilderCamera.close model.cameraGlobe
                , moveMode = Nothing
                , notice = Nothing
              }
            , Cmd.none
            , Stay
            )

        SnapshotMsg sMsg ->
            let
                ( nextSnapshot, snapCmd ) =
                    Snapshot.update
                        { effects = GameSnapshot.effects
                        , viewSize = { width = model.width, height = canvasHeight model }
                        , buildScene =
                            \_ ->
                                Snapshot.viewportScene
                                    { extraTriangles = []
                                    , framesExtraTriangles = Nothing
                                    }
                                    model.studio.viewport
                        , animMotion = Nothing
                        }
                        sMsg
                        model.snapshot
            in
            ( { model | snapshot = nextSnapshot }, snapCmd, Stay )

        NoOp ->
            ( model, Cmd.none, Stay )


loadImportedInput : String -> Model -> ( Model, Cmd Msg, Outcome )
loadImportedInput raw model =
    case Ingest.decodeElementInput Nothing raw of
        Ok decoded ->
            case Bounds.validateDocument decoded.document of
                Ok _ ->
                    let
                        ( nextStudio, resetCmd, events ) =
                            Core.resetDocument decoded.document model.studio

                        ( fittedStudio, fitCmd ) =
                            Core.fitView nextStudio

                        closed =
                            setTab model.lastPartTab model
                    in
                    ( withTidy
                        { closed
                            | studio = fittedStudio
                            , elementName = decoded.title
                            , elementCategory = City.Types.Custom
                            , templateId = Nothing
                            , baseLocked = Editor.baseplateIntact decoded.document
                            , pasteText = ""
                            , pasteError = Nothing
                        }
                    , Cmd.batch (Cmd.map StudioMsg resetCmd :: Cmd.map StudioMsg fitCmd :: List.map eventCmd events)
                    , Stay
                    )

                Err (issue :: _) ->
                    ( { model | pasteError = Just (T.boundsIssueText model.language issue) }, Cmd.none, Stay )

                Err [] ->
                    ( model, Cmd.none, Stay )

        Err err ->
            ( { model | pasteError = Just err }, Cmd.none, Stay )


qrRejectionMessage : Language -> SharedQr.ScanRejection -> String
qrRejectionMessage lang reason =
    case reason of
        SharedQr.OtherGameLink _ ->
            T.tr lang
                "That QR code is for another Brick game, not a Brick City lot."
                "Tuo QR-koodi on toiseen palikkapeliin, ei Palikkakaupungin tontille."

        SharedQr.PlayLink ->
            T.tr lang
                "That QR code is a Brick Play link. Paste a #b/... build link instead."
                "Tuo QR-koodi on Palikkaleikin linkki. Liitä sen sijaan #b/...-rakennuslinkki."

        SharedQr.RoomLink ->
            T.tr lang
                "That QR code is a room invite, not a build link."
                "Tuo QR-koodi on huonekutsu, ei rakennuslinkki."

        SharedQr.NotABuildLink ->
            T.tr lang
                "That QR code does not contain a valid build link."
                "Tuossa QR-koodissa ei ole kelvollista rakennuslinkkiä."


runCoreUnchecked : (Core.Model -> ( Core.Model, Cmd Core.Msg, List Core.Event )) -> Model -> ( Model, Cmd Msg )
runCoreUnchecked step model =
    let
        ( studio, cmd, events ) =
            step model.studio
    in
    ( { model | studio = studio }
    , Cmd.batch (Cmd.map StudioMsg cmd :: List.map eventCmd events)
    )


{-| Run a `Studio.Core` step while protecting the anchored 8x8 baseplate and
strictly enforcing `-80..80` X/Z bounds and max height `32` plates (`256` LDU).
If the step causes any non-drag violation or breaks the baseplate, reject it
and tell the builder why!
-}
runCore : (Core.Model -> ( Core.Model, Cmd Core.Msg, List Core.Event )) -> Model -> ( Model, Cmd Msg )
runCore step model =
    let
        ( next, cmd, _ ) =
            runCoreEvents step model
    in
    ( next, cmd )


runCoreEvents : (Core.Model -> ( Core.Model, Cmd Core.Msg, List Core.Event )) -> Model -> ( Model, Cmd Msg, List Core.Event )
runCoreEvents step model =
    let
        wasDragging =
            Core.isDragging model.studio

        beforeDoc =
            Core.getDocument model.studio

        ( studio, cmd, events ) =
            step model.studio

        isNowDragging =
            Core.isDragging studio

        dragJustEnded =
            wasDragging && not isNowDragging

        afterDoc =
            Core.getDocument studio

        docMutated =
            afterDoc /= beforeDoc

        baseOk =
            not model.baseLocked
                || not (Editor.baseplateIntact beforeDoc)
                || Editor.baseplateIntact afterDoc

        boundsResult =
            Bounds.validateDocument afterDoc

        cancelOrRevert msgText =
            if wasDragging then
                let
                    ( cancelled, cancelCmd, cancelEvents ) =
                        Core.cancelDrag model.studio
                in
                ( { model | studio = cancelled, notice = Just msgText }
                , Cmd.batch (Cmd.map StudioMsg cancelCmd :: List.map eventCmd cancelEvents)
                , cancelEvents
                )

            else
                ( { model | notice = Just msgText }, Cmd.none, [] )
    in
    if not baseOk then
        if isNowDragging then
            ( { model | studio = studio, notice = Just (T.editorKeepBaseText model.language) }
            , Cmd.batch (Cmd.map StudioMsg cmd :: List.map eventCmd events)
            , events
            )

        else
            cancelOrRevert (T.editorKeepBaseText model.language)

    else if docMutated || dragJustEnded then
        case boundsResult of
            Ok _ ->
                ( { model | studio = studio, notice = Nothing }
                , Cmd.batch (Cmd.map StudioMsg cmd :: List.map eventCmd events)
                , events
                )

            Err (issue :: _) ->
                if isNowDragging then
                    ( { model | studio = studio, notice = Just (T.boundsIssueText model.language issue) }
                    , Cmd.batch (Cmd.map StudioMsg cmd :: List.map eventCmd events)
                    , events
                    )

                else
                    cancelOrRevert (T.boundsIssueText model.language issue)

            Err [] ->
                ( { model | studio = studio, notice = Nothing }
                , Cmd.batch (Cmd.map StudioMsg cmd :: List.map eventCmd events)
                , events
                )

    else
        ( { model | studio = studio }
        , Cmd.batch (Cmd.map StudioMsg cmd :: List.map eventCmd events)
        , events
        )


isLockedBase : Model -> Document.Placement -> Bool
isLockedBase model placement =
    model.baseLocked && Editor.isBaseplatePlacement placement


canMove : Model -> Bool
canMove model =
    MoveMode.canMove (isLockedBase model) model.studio


openMoveMode : Model -> Model
openMoveMode model =
    case MoveMode.openSelection (isLockedBase model) model.studio of
        Just selection ->
            { model | moveMode = Just selection, notice = Nothing }

        Nothing ->
            model


keepMoveMode : Model -> Model -> Model
keepMoveMode before after =
    let
        otherTabOpened =
            after.activeTab /= before.activeTab && not (isPartDrawerTab after.activeTab)
    in
    if MoveMode.keepOpen after.moveMode after.studio otherTabOpened then
        after

    else
        { after | moveMode = Nothing }


isDoubleClick : Core.Event -> Bool
isDoubleClick event =
    case event of
        Core.DoubleClickedAt _ _ ->
            True

        _ ->
            False


isTap : Core.Event -> Bool
isTap event =
    case event of
        Core.TappedAt _ _ ->
            True

        _ ->
            False


eventCmd : Core.Event -> Cmd Msg
eventCmd event =
    case event of
        Core.FlattenRequested payload ->
            GamePorts.requestGeometryFlatten payload

        _ ->
            Cmd.none


baseSelected : Model -> Bool
baseSelected model =
    model.baseLocked
        && (Core.getPlacements model.studio
                |> List.any (\p -> Set.member p.id model.studio.selection && Editor.isBaseplatePlacement p)
           )


requestThumbnails : Model -> Cmd Msg
requestThumbnails model =
    let
        missing =
            Editor.parts
                |> List.filter (\p -> not (Dict.member (PartCard.thumbnailKey p.file model.colour) model.thumbnails))
    in
    if List.isEmpty missing then
        Cmd.none

    else
        Ports.requestThumbnails
            (List.map
                (\p ->
                    { file = p.file
                    , color = model.colour
                    , rgb = Colors.resolveColor model.colour 16 |> (\c -> [ c.r, c.g, c.b ])
                    }
                )
                missing
            )


{-| Subscriptions for `Studio.Core`, geometry flattening worker, file drops,
and rendered part thumbnails.
-}
subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Sub.map StudioMsg (Core.subscriptions model.studio)
        , GamePorts.geometryFlattened (StudioMsg << Core.geometryFlattened)
        , GamePorts.geometryFlattenFailed (StudioMsg << Core.geometryFlattenFailed)
        , GamePorts.fileContentReceived FileContentReceived
        , GamePorts.fileLoadError FileLoadError
        , GamePorts.clipboardRead ClipboardPasted
        , GamePorts.clipboardReadFailed ClipboardFailed
        , Ports.thumbnailLoaded ThumbnailLoaded
        , GameSnapshot.subscriptions SnapshotMsg model.snapshot
        , if model.activeTab == ImportBuildTab then
            Browser.Events.onKeyDown (Modal.modalKeyDecoder CloseOverlayTab)

          else
            Sub.none
        ]



-- ── View ─────────────────────────────────────────────────────────────────────


dockHeightFor : Model -> Int
dockHeightFor model =
    let
        baseHeight =
            if BuilderLayout.isShortLandscape model.height then
                -- A phone on its side: the dock's tabs and tools stay on one row that
                -- scrolls sideways (`short:` in `dockHeaderRow`), so one row's height
                -- leaves the palette its full size.
                164

            else if BuilderLayout.isNarrow model.width then
                -- A phone upright: colours get a row of their own above the parts
                -- (`partsDrawerBody`), so the parts row is not pushed off the screen.
                272

            else if model.width < 1280 then
                -- Below xl (1280px), `dockHeaderRow` may wrap tabs above the
                -- action toolbar (2 rows = ~105px), so reserve room for both
                -- rows plus the 74px part cards without clipping.
                204

            else
                164
    in
    if model.moveMode /= Nothing && BuilderLayout.isNarrow model.width then
        baseHeight + 50

    else
        baseHeight


{-| The tallest screen counted as short (a phone on its side); `main.css`'s
`short:` variant uses the same height.
-}
shortScreenHeight : Int
shortScreenHeight =
    BuilderLayout.shortScreenHeight


templatesDrawerHeight : Model -> Int
templatesDrawerHeight model =
    min 264 (max 210 (model.height // 2 - 20))


tabDrawerHeight : Model -> BuilderTab -> Int
tabDrawerHeight model tab =
    case tab of
        TemplatesTab ->
            templatesDrawerHeight model

        _ ->
            dockHeightFor model


canvasHeight : Model -> Int
canvasHeight model =
    if Snapshot.isOpen model.snapshot then
        max 180 model.height

    else
        max 180 (model.height - tabDrawerHeight model model.activeTab)


slugifyFilename : String -> String
slugifyFilename raw =
    let
        clean : String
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
        "brick-city-lot"

    else
        clean


{-| Current lot-local camera of the Element Editor.
-}
camera : Model -> Camera
camera model =
    model.studio.viewport.camera


{-| Set the lot-local camera of the Element Editor (used to hand off the City
View camera angle seamlessly on entry).
-}
setCamera : Camera -> Model -> Model
setCamera cam model =
    { model | studio = Core.setCamera cam model.studio }


{-| Set a minimum `sceneRadius` (in LDU) on the editor camera so surrounding
in-world city blocks stay inside the far clip plane.
-}
setMinSceneRadius : Float -> Model -> Model
setMinSceneRadius radius model =
    { model | studio = Core.setMinSceneRadius radius model.studio }


{-| Render the full 3D Element Editor screen with its standalone drafting table.
-}
view : Model -> Html Msg
view model =
    viewInternal Nothing model


{-| Render the 3D Element Editor embedded directly inside the live 3D city world
supplied by `backdropEntities` (drawn before the edited bricks, while keeping
the 8x8 lot curb and 32-plate boundary cage as foreground guides).
-}
viewWithBackdrop : (Camera -> Float -> List WebGL.Entity) -> Model -> Html Msg
viewWithBackdrop backdropEntities model =
    viewInternal (Just backdropEntities) model


viewInternal : Maybe (Camera -> Float -> List WebGL.Entity) -> Model -> Html Msg
viewInternal maybeBackdrop model =
    let
        measured =
            model.measuredBounds

        hasViolations =
            model.hasBoundsViolation

        cameraOpen =
            Snapshot.isOpen model.snapshot

        hasBackdrop =
            maybeBackdrop /= Nothing && not cameraOpen

        hideForCamera node =
            if cameraOpen then
                text ""

            else
                node
    in
    div
        [ Attr.class
            ("hud-scope absolute inset-0 overflow-hidden text-slate-50 font-sans select-none "
                ++ (if hasBackdrop then
                        "bg-sky-900"

                    else
                        "bg-slate-950"
                   )
            )
        , Attr.attribute "data-testid" "lot-builder-page"
        ]
        [ div
            [ Attr.class "absolute top-0 left-0 touch-none"
            , Attr.style "width" (px model.width)
            , Attr.style "height" (px (canvasHeight model))
            , Html.Events.on "pointerdown" (Decode.succeed CanvasTapped)
            ]
            [ Html.map StudioMsg
                (Core.viewWithBackdrop
                    { width = model.width
                    , height = canvasHeight model
                    , backgroundEntities =
                        if cameraOpen then
                            \_ _ -> []

                        else
                            case maybeBackdrop of
                                Just fn ->
                                    fn

                                Nothing ->
                                    \_ _ -> []
                    , extraEntities =
                        \cam aspect ->
                            if cameraOpen then
                                []

                            else if hasBackdrop then
                                LotGuide.inWorldEntities
                                    { heightPlates = measured.heightPlates
                                    , hasViolations = hasViolations
                                    }
                                    cam
                                    aspect

                            else
                                LotGuide.entities
                                    { heightPlates = measured.heightPlates
                                    , hasViolations = hasViolations
                                    }
                                    cam
                                    aspect
                    }
                    model.studio
                )
            ]
        , hideForCamera (topBar model measured.heightPlates hasViolations)
        , hideForCamera (noticeView model)
        , hideForCamera
            (if BuilderCamera.isOpen model.cameraGlobe then
                BuilderCamera.viewOverlay
                    { camera = model.studio.viewport.camera
                    , lightDirection = Core.lightDirection model.studio
                    , onPress = GlobePress
                    , onMove = GlobeMove
                    , onRelease = GlobeRelease
                    , onZoom = GlobeZoom
                    , onZoomDone = GlobeZoomDone
                    , onReset = FitView
                    , extras =
                        [ Button.icon
                            { icon = Icon.feather "camera"
                            , label = I18n.cameraTakeSnapshot model.language
                            , shortcut = Nothing
                            , pressed = Nothing
                            , enabled = True
                            , showLabel = False
                            }
                            OpenSnapshot
                        ]
                    , closeLabel = T.tr model.language "Close camera globe" "Sulje kamerapallo"
                    , onClose = CloseCameraGlobe
                    , bottomOffset = tabDrawerHeight model model.activeTab
                    }

             else
                text ""
            )
        , hideForCamera (bottomDock model)
        , hideForCamera
            (case model.activeTab of
                ImportBuildTab ->
                    viewImportModal model

                LimitsTab ->
                    viewLimitsModal model measured

                _ ->
                    text ""
            )
        , Html.map SnapshotMsg
            (Snapshot.view model.language { width = model.width, height = canvasHeight model } model.snapshot)
        ]


topBar : Model -> Int -> Bool -> Html Msg
topBar model heightPlates hasViolations =
    let
        lang =
            model.language

        measured =
            model.measuredBounds

        heightPct =
            min 100 (max 0 (round (toFloat heightPlates / toFloat Bounds.maxHeightPlates * 100)))

        meterColor =
            if hasViolations || heightPlates > Bounds.maxHeightPlates then
                Brand.brandRed

            else if heightPlates >= 28 then
                Brand.legoYellow

            else
                Brand.rainbowBrightLightBlue

        meterBorderClass =
            if hasViolations || heightPlates > Bounds.maxHeightPlates then
                "border-rose-400/70 text-rose-200"

            else if heightPlates >= 28 then
                "border-amber-300/60 text-amber-200"

            else if model.activeTab == LimitsTab then
                "border-brand-yellow text-white"

            else
                "border-white/15 text-slate-100 hover:border-white/30"

        coordTag =
            "(" ++ String.fromInt (model.coord.col + 1) ++ "," ++ String.fromInt (model.coord.row + 1) ++ ")"

        tidyCount =
            List.length model.tidyFixes

        hasTidyFixes =
            tidyCount > 0

        saveOverBudget =
            overBudget model

        saveDisabled =
            saveOverBudget /= Nothing

        saveTitle =
            case saveOverBudget of
                Just missing ->
                    T.saveAndReturnButton lang ++ " (" ++ T.simOverBudgetShort lang missing ++ ")"

                Nothing ->
                    T.saveAndReturnButton lang
    in
    div
        [ Attr.class "absolute top-0 left-0 right-0 z-30 flex flex-wrap items-center justify-between gap-2 pointer-events-none"
        , Attr.style "padding" BuilderLayout.safeTopBarPadding
        , Attr.attribute "data-testid" "builder-topbar"
        ]
        [ div [ Attr.class "pointer-events-auto flex items-center gap-1.5 min-w-0" ]
            [ button
                [ Attr.type_ "button"
                , onClick Finish
                , Attr.disabled saveDisabled
                , Attr.attribute "data-testid" "save-lot-button"
                , Attr.title saveTitle
                , Attr.attribute "aria-label" saveTitle
                , Attr.class
                    ("touch-target inline-flex items-center gap-1.5 h-10 px-3.5 sm:px-4 rounded-full font-extrabold text-xs sm:text-sm shadow-xl shrink-0 "
                        ++ (if saveDisabled then
                                "bg-slate-700 text-slate-400 cursor-not-allowed opacity-70"

                            else
                                "bg-brand-yellow text-brand cursor-pointer active:brightness-110"
                           )
                    )
                ]
                [ XboxHints.smallHintOrIcon model.xboxConnected BtnStart (FeatherIcons.check |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [])
                , span [ Attr.class "hidden md:tall:inline" ] [ text (T.saveAndReturnButton lang) ]
                , span [ Attr.class "md:tall:hidden" ] [ text (T.saveAndReturnShort lang) ]
                ]
            , button
                [ Attr.type_ "button"
                , onClick Cancel
                , Attr.attribute "data-testid" "cancel-lot-button"
                , Attr.title (T.cancelButton lang)
                , Attr.attribute "aria-label" (T.cancelButton lang)
                , Attr.class "touch-target inline-flex items-center justify-center w-10 h-10 rounded-full bg-slate-900/80 backdrop-blur-md border border-white/15 text-slate-200 cursor-pointer shadow-lg hover:bg-slate-800/90 shrink-0"
                ]
                [ XboxHints.smallHintOrIcon model.xboxConnected BtnB (FeatherIcons.x |> FeatherIcons.withSize 17 |> FeatherIcons.toHtml []) ]
            , div [ Attr.class "inline-flex items-center gap-1.5 h-10 px-3 rounded-full bg-slate-900/80 backdrop-blur-md border border-white/15 shadow-lg min-w-0" ]
                [ span [ Attr.class "text-[11px] font-mono font-bold text-brand-yellow shrink-0" ]
                    [ text coordTag ]
                , input
                    [ Attr.type_ "text"
                    , Attr.value model.elementName
                    , onInput NameChanged
                    , Attr.attribute "aria-label" (T.tr lang "Element name" "Elementin nimi")
                    , Attr.attribute "data-testid" "element-name-input"
                    , Attr.class "w-24 sm:w-36 bg-transparent border-b border-transparent focus:border-brand-yellow outline-none text-xs sm:text-sm font-bold text-white truncate"
                    ]
                    []
                , span [ Attr.class "text-slate-400 hidden sm:inline shrink-0" ]
                    [ FeatherIcons.edit |> FeatherIcons.withSize 12 |> FeatherIcons.toHtml [] ]
                ]
            , button
                [ Attr.type_ "button"
                , onClick (SelectTab LimitsTab)
                , Attr.attribute "data-testid" "lot-type-chip"
                , Attr.title (T.lotTypeHeading lang)
                , Attr.attribute "aria-label" (T.lotTypeHeading lang ++ ": " ++ lotTypeName lang model.elementCategory)
                , Attr.class "touch-target hidden sm:inline-flex items-center h-10 px-3 rounded-full bg-slate-900/80 backdrop-blur-md border border-white/15 text-[11px] font-bold text-slate-200 cursor-pointer shadow-lg hover:border-white/30 shrink-0"
                ]
                [ text (lotTypeName lang model.elementCategory) ]
            , case model.budget of
                Just funds ->
                    let
                        after =
                            funds - editCost model

                        label =
                            T.simBudgetAfterLabel lang after
                    in
                    button
                        [ Attr.type_ "button"
                        , onClick (SelectTab LimitsTab)
                        , Attr.attribute "data-testid" "editor-budget-pill"
                        , Attr.title label
                        , Attr.attribute "aria-label" label
                        , Attr.class
                            ("touch-target inline-flex items-center gap-1.5 h-10 px-3 rounded-full bg-slate-900/80 backdrop-blur-md border text-xs font-mono font-bold tabular-nums cursor-pointer shadow-lg shrink-0 "
                                ++ (if after < 0 then
                                        "border-rose-400/70 text-rose-200"

                                    else
                                        "border-white/15 text-brand-yellow"
                                   )
                            )
                        ]
                        [ FeatherIcons.disc |> FeatherIcons.withSize 13 |> FeatherIcons.toHtml []
                        , text (String.fromInt after)
                        ]

                Nothing ->
                    text ""
            ]
        , div [ Attr.class "pointer-events-auto flex items-center gap-1.5 ml-auto" ]
            [ button
                [ Attr.type_ "button"
                , onClick TidyUp
                , Attr.attribute "data-testid" "top-tidy-button"
                , Attr.title
                    (if hasTidyFixes then
                        T.tidyUpLabel lang ++ " (" ++ String.fromInt tidyCount ++ ")"

                     else
                        T.tidyUpCleanLabel lang
                    )
                , Attr.attribute "aria-label"
                    (if hasTidyFixes then
                        T.tidyUpLabel lang ++ " (" ++ String.fromInt tidyCount ++ ")"

                     else
                        T.tidyUpCleanLabel lang
                    )
                , Attr.disabled (not hasTidyFixes)
                , Attr.class
                    ("touch-target inline-flex items-center gap-1.5 h-10 px-2.5 sm:px-3 rounded-full border text-xs font-extrabold whitespace-nowrap shrink-0 transition-all "
                        ++ (if hasTidyFixes then
                                "bg-brand-yellow border-brand-yellow text-brand cursor-pointer shadow-lg animate-pulse"

                            else
                                "bg-slate-900/80 border-white/15 text-slate-400 opacity-60 cursor-default"
                           )
                    )
                ]
                [ (if hasTidyFixes then
                    FeatherIcons.crosshair

                   else
                    FeatherIcons.checkCircle
                  )
                    |> FeatherIcons.withSize 14
                    |> FeatherIcons.toHtml []
                , span [ Attr.class "hidden lg:inline" ]
                    [ text
                        (if hasTidyFixes then
                            T.tidyUpLabel lang ++ " (" ++ String.fromInt tidyCount ++ ")"

                         else
                            T.tidyUpLabel lang
                        )
                    ]
                , if hasTidyFixes then
                    span [ Attr.class "lg:hidden font-mono" ] [ text (String.fromInt tidyCount) ]

                  else
                    text ""
                ]
            , div
                -- Not on a phone, where the top bar would run off the screen; the
                -- limits panel behind the height meter has the count too.
                [ Attr.class "hidden sm:tall:inline-flex items-center gap-1.5 h-10 px-2.5 sm:px-3 rounded-full bg-slate-900/80 backdrop-blur-md border border-white/15 shadow-lg shrink-0"
                , Attr.attribute "data-testid" "part-counter"
                , Attr.title (T.editorPartsLabel lang measured.partCount)
                , Attr.attribute "aria-label" (T.editorPartsLabel lang measured.partCount)
                ]
                [ span [ Attr.class "text-slate-400 shrink-0" ]
                    [ FeatherIcons.box |> FeatherIcons.withSize 13 |> FeatherIcons.toHtml [] ]
                , span [ Attr.class "text-xs font-mono font-bold text-white tabular-nums" ]
                    [ text (String.fromInt measured.partCount ++ " " ++ T.tr lang "pcs" "kpl") ]
                ]
            , button
                [ Attr.type_ "button"
                , onClick (SelectTab LimitsTab)
                , Attr.attribute "data-testid" "height-indicator"
                , Attr.attribute "data-limits-toggle" ""
                , Attr.title (T.editorLimitsTab lang)
                , Attr.attribute "aria-label" (T.editorHeightLabel lang heightPlates)
                , Attr.class ("touch-target inline-flex items-center gap-2.5 h-10 px-3 rounded-full bg-slate-900/80 backdrop-blur-md border shadow-lg cursor-pointer transition-all " ++ meterBorderClass)
                ]
                [ span [ Attr.class "text-xs font-mono font-bold tabular-nums whitespace-nowrap" ]
                    [ text (T.heightMeterLabel lang heightPlates) ]
                , div
                    [ Attr.attribute "data-testid" "height-progress-bar"
                    , Attr.class "hidden sm:block w-24 h-2 rounded-full bg-slate-950/90 border border-white/10 overflow-hidden shrink-0"
                    ]
                    [ div
                        [ Attr.class "h-full rounded-full transition-all duration-200"
                        , Attr.style "width" (String.fromInt heightPct ++ "%")
                        , Attr.style "background" meterColor
                        ]
                        []
                    ]
                ]
            , div [ Attr.class "inline-flex items-center gap-1 p-1 rounded-full bg-slate-900/80 backdrop-blur-md border border-white/15 shadow-lg" ]
                [ button
                    [ Attr.type_ "button"
                    , onClick (SelectTab ImportBuildTab)
                    , Attr.attribute "data-import-toggle" ""
                    , Attr.title (T.editorOpenTab lang)
                    , Attr.attribute "aria-label" (T.editorOpenTab lang)
                    , Attr.class
                        ("touch-target w-8 h-8 inline-flex items-center justify-center rounded-full cursor-pointer transition-all "
                            ++ (if model.activeTab == ImportBuildTab then
                                    "bg-brand-yellow text-brand"

                                else
                                    "text-slate-200 hover:bg-white/10"
                               )
                        )
                    ]
                    [ FeatherIcons.share2 |> FeatherIcons.withSize 15 |> FeatherIcons.toHtml [] ]
                , button
                    [ Attr.type_ "button"
                    , onClick FitView
                    , Attr.title (T.fitViewLabel lang)
                    , Attr.attribute "aria-label" (T.fitViewLabel lang)
                    , Attr.class "touch-target w-8 h-8 inline-flex items-center justify-center rounded-full text-slate-200 hover:bg-white/10 cursor-pointer transition-all"
                    ]
                    [ XboxHints.smallHintOrIcon model.xboxConnected BtnR3 (FeatherIcons.maximize |> FeatherIcons.withSize 15 |> FeatherIcons.toHtml []) ]
                , button
                    [ Attr.type_ "button"
                    , onClick OpenSnapshot
                    , Attr.attribute "data-testid" "builder-render-button"
                    , Attr.title (I18n.cameraTakeSnapshot lang)
                    , Attr.attribute "aria-label" (I18n.cameraTakeSnapshot lang)
                    , Attr.class "touch-target w-8 h-8 inline-flex items-center justify-center rounded-full text-slate-200 hover:bg-white/10 cursor-pointer transition-all"
                    ]
                    [ FeatherIcons.camera |> FeatherIcons.withSize 15 |> FeatherIcons.toHtml [] ]
                ]
            , BuilderCamera.viewToggleButton
                { open = BuilderCamera.isOpen model.cameraGlobe
                , label = T.tr lang "Camera globe" "Kamerapallo"
                , onToggle = ToggleCameraGlobe
                , testId = Just "camera-globe-toggle"
                }
            ]
        ]


noticeView : Model -> Html Msg
noticeView model =
    case model.notice of
        Just message ->
            div
                [ Attr.attribute "role" "status"
                , Attr.attribute "data-testid" "builder-notice"
                , Attr.class "pointer-events-none absolute left-1/2 -translate-x-1/2 top-16 z-30 w-max max-w-[min(32em,calc(100%-2rem))] px-[1.3em] py-[0.4em] rounded-full bg-slate-900/90 backdrop-blur-md border border-brand-yellow/50 text-brand-yellow hud-notice-text font-bold text-center shadow-xl"
                ]
                [ text message ]

        Nothing ->
            text ""


bottomDock : Model -> Html Msg
bottomDock model =
    let
        isTemplates =
            model.activeTab == TemplatesTab

        activePartTab =
            if isPartDrawerTab model.activeTab then
                model.activeTab

            else
                model.lastPartTab

        height =
            tabDrawerHeight model model.activeTab
    in
    div
        [ Attr.attribute "data-testid" "builder-dock"
        , Attr.class "absolute left-0 right-0 bottom-0 z-20 flex flex-col gap-2 bg-slate-900/85 backdrop-blur-md border-t border-white/15 shadow-2xl box-border"
        , Attr.style "padding" BuilderLayout.safeDockPadding
        , Attr.style "height" (BuilderLayout.safeDockHeightCss height)
        ]
        [ dockHeaderRow model
        , if isTemplates then
            templatesDrawerBody model

          else
            partsDrawerBody model activePartTab
        ]


dockHeaderRow : Model -> Html Msg
dockHeaderRow model =
    let
        lang =
            model.language

        isTemplates =
            model.activeTab == TemplatesTab

        activeDockTab =
            if isTemplates then
                TemplatesTab

            else if isPartDrawerTab model.activeTab then
                model.activeTab

            else
                model.lastPartTab

        dockTabBtn tab testId label =
            let
                active =
                    activeDockTab == tab
            in
            button
                [ Attr.type_ "button"
                , onClick (SelectTab tab)
                , Attr.attribute "data-testid" testId
                , Attr.attribute "aria-pressed" (boolAttr active)
                , Attr.class
                    ("touch-target px-3 h-8 sm:h-9 rounded-full text-xs font-bold whitespace-nowrap cursor-pointer transition-all "
                        ++ (if active then
                                "bg-brand-yellow text-brand shadow-sm font-extrabold"

                            else
                                "text-slate-300 hover:text-white hover:bg-white/10"
                           )
                    )
                ]
                [ text label ]
    in
    div [ Attr.class "flex flex-wrap short:flex-nowrap xl:flex-nowrap short:overflow-x-auto xl:overflow-x-auto palette-scroll-x items-center justify-between gap-2 pb-1.5 border-b border-white/10 shrink-0" ]
        [ div [ Attr.class "inline-flex short:shrink-0 xl:shrink-0 items-center gap-1 p-1 rounded-full bg-slate-950/65 border border-white/10 overflow-x-auto palette-scroll-x max-w-full short:max-w-none xl:max-w-none" ]
            ((if model.xboxConnected then
                [ XboxHints.badgeSmall BtnLB ]

              else
                []
             )
                ++ [ dockTabBtn BricksTab "dock-tab-bricks" (T.tabBricksLabel lang)
                   , dockTabBtn PlatesTilesTab "dock-tab-plates" (T.tabPlatesTilesLabel lang)
                   , dockTabBtn SnotSlopesTab "dock-tab-snot" (T.tabSnotSlopesLabel lang)
                   , dockTabBtn TemplatesTab "dock-tab-templates" (T.tabTemplatesLabel lang)
                   ]
                ++ (if model.xboxConnected then
                        [ XboxHints.badgeSmall BtnRB ]

                    else
                        []
                   )
            )
        , if model.moveMode /= Nothing && not isTemplates then
            movementControls model

          else
            dockActionToolbar model (not isTemplates)
        ]


movementControls : Model -> Html Msg
movementControls model =
    let
        lang =
            model.language
    in
    MoveMode.toolbar
        { language = lang
        , width = model.width
        , movable = canMove model
        , canUndo = Core.canUndo model.studio
        , canRedo = Core.canRedo model.studio
        , stepSize = model.stepSize
        , toolbarLabel = T.tr lang "Movement tools" "Siirtotyökalut"
        , undoLabel = T.tr lang "Undo" "Kumoa"
        , redoLabel = T.tr lang "Redo" "Tee uudelleen"
        , moveLeftLabel = T.tr lang "Move left" "Siirrä vasemmalle"
        , moveRightLabel = T.tr lang "Move right" "Siirrä oikealle"
        , moveAwayLabel = T.tr lang "Move away" "Siirrä loitommas"
        , moveTowardLabel = T.tr lang "Move toward" "Siirrä lähemmäs"
        , moveUpLabel = T.tr lang "Move up" "Siirrä ylös"
        , moveDownLabel = T.tr lang "Move down" "Siirrä alas"
        , stepGroupLabel = T.tr lang "Move step" "Siirtoaskel"
        , bitLabel = T.tr lang "Bit" "Pikku"
        , doneLabel = T.tr lang "Done" "Valmis"
        , onUndo = Undo
        , onRedo = Redo
        , onMove = MoveSelected
        , onSetStepSize = SetStepSize
        , onClose = CloseMoveMode
        }


dockActionToolbar : Model -> Bool -> Html Msg
dockActionToolbar model showPartTools =
    let
        lang =
            model.language

        hasSelection =
            Core.hasSelection model.studio

        onBase =
            baseSelected model

        canEditSelection =
            hasSelection && not onBase

        tidyCount =
            List.length model.tidyFixes
    in
    BuilderToolbar.view
        { toolbarLabel = T.tr lang "Part tools" "Palatyökalut"
        , testId = "builder-action-toolbar"
        , xboxConnected = model.xboxConnected
        , leading =
            [ BuilderHealth.viewTidyButton
                { count = tidyCount
                , label = T.tidyUpLabel lang
                , cleanLabel = T.tidyUpCleanLabel lang
                , compact = model.width < 1440
                , onClick = TidyUp
                , testId = Just "tidy-up-button"
                }
            , boundsSafetyBadge model
            ]
        , undo =
            { enabled = Core.canUndo model.studio
            , label = T.tr lang "Undo" "Kumoa"
            , msg = Undo
            , xboxHint = Just BtnView
            , testId = Just "undo-button"
            }
        , redo =
            { enabled = Core.canRedo model.studio
            , label = T.tr lang "Redo" "Tee uudelleen"
            , msg = Redo
            , xboxHint = Nothing
            , testId = Just "redo-button"
            }
        , turnLeft =
            { enabled = canEditSelection
            , label = T.tr lang "Turn left" "Käännä vasemmalle"
            , msg = Turn TurnLeft
            , xboxHint = Nothing
            , testId = Just "turn-left-button"
            }
        , turnRight =
            { enabled = canEditSelection
            , label = T.tr lang "Turn right" "Käännä oikealle"
            , msg = Turn TurnRight
            , xboxHint = Just BtnY
            , testId = Just "turn-right-button"
            }
        , tipForward =
            Just
                { enabled = canEditSelection
                , label = T.tr lang "Tip forward" "Kallista eteenpäin"
                , msg = Turn TipForward
                , xboxHint = Nothing
                , testId = Just "tip-forward-button"
                }
        , raise =
            { enabled = canEditSelection
            , label = T.tr lang "Raise" "Nosta"
            , msg = Raise
            , xboxHint = Just BtnRT
            , testId = Just "raise-button"
            }
        , lower =
            { enabled = canEditSelection
            , label = T.tr lang "Lower" "Laske"
            , msg = Lower
            , xboxHint = Just BtnLT
            , testId = Just "lower-button"
            }
        , duplicate = Nothing
        , copy =
            Just
                { enabled = canEditSelection
                , label = T.tr lang "Copy" "Kopioi"
                , msg = CopySelected
                , xboxHint = Nothing
                , testId = Just "copy-part-button"
                }
        , paste =
            Just
                { enabled = True
                , label = T.tr lang "Paste" "Liitä"
                , msg = PasteSelected
                , xboxHint = Nothing
                , testId = Just "paste-part-button"
                }
        , delete =
            { enabled = canEditSelection
            , label =
                if onBase then
                    T.editorKeepBaseText lang

                else
                    T.tr lang "Delete" "Poista"
            , msg = DeleteSelected
            , xboxHint = Just BtnX
            , testId = Just "delete-part-button"
            }
        , trailing =
            if showPartTools then
                [ searchToggleButton model
                , lockButton model
                ]

            else
                []
        }


boundsSafetyBadge : Model -> Html Msg
boundsSafetyBadge model =
    let
        lang =
            model.language

        hasViolation =
            model.hasBoundsViolation

        nearCeiling =
            model.measuredBounds.heightPlates >= 28

        ( icon, textLabel, badgeClass ) =
            if hasViolation then
                ( FeatherIcons.alertTriangle
                , T.boundsExceededShort lang
                , "bg-rose-500/20 border-rose-400/50 text-rose-300 hover:bg-rose-500/30"
                )

            else if nearCeiling then
                ( FeatherIcons.alertCircle
                , T.boundsCeilingShort lang
                , "bg-amber-500/20 border-amber-400/50 text-amber-300 hover:bg-amber-500/30"
                )

            else
                ( FeatherIcons.shield
                , T.boundsSafeShort lang
                , "bg-emerald-500/15 border-emerald-400/30 text-emerald-300 hover:bg-emerald-500/25"
                )
    in
    button
        [ Attr.type_ "button"
        , onClick (SelectTab LimitsTab)
        , Attr.attribute "data-testid" "bounds-safety-indicator"
        , Attr.title (T.editorBoundsOk lang)
        , Attr.attribute "aria-label" (T.editorBoundsOk lang)
        , Attr.class ("touch-target inline-flex items-center gap-1.5 h-9 px-2.5 rounded-full border text-xs font-bold cursor-pointer transition-all shrink-0 " ++ badgeClass)
        ]
        [ icon |> FeatherIcons.withSize 13 |> FeatherIcons.toHtml []
        , span [ Attr.class "hidden sm:inline font-mono text-[11px]" ] [ text textLabel ]
        ]


searchToggleButton : Model -> Html Msg
searchToggleButton model =
    let
        label =
            T.searchPartsPlaceholder model.language

        active =
            model.catalogSearchOpen || not (String.isEmpty (String.trim model.catalogFilter))
    in
    button
        [ Attr.type_ "button"
        , onClick ToggleSearch
        , Attr.attribute "data-testid" "toggle-search-button"
        , Attr.title label
        , Attr.attribute "aria-label" label
        , Attr.class
            ("touch-target inline-flex items-center justify-center w-9 h-9 shrink-0 rounded-full border cursor-pointer transition-all "
                ++ (if active then
                        "bg-brand-yellow border-brand-yellow text-brand"

                    else
                        "bg-slate-800/80 border-white/15 text-slate-200 hover:bg-slate-700"
                   )
            )
        ]
        [ FeatherIcons.search |> FeatherIcons.withSize 15 |> FeatherIcons.toHtml [] ]


lockButton : Model -> Html Msg
lockButton model =
    let
        lang =
            model.language

        label =
            if model.baseLocked then
                T.tr lang "8×8 baseplate locked" "8×8-pohjalevy lukittu"

            else
                T.tr lang "8×8 baseplate unlocked" "8×8-pohjalevy avattu"
    in
    button
        [ Attr.type_ "button"
        , onClick ToggleBaseLock
        , Attr.title label
        , Attr.attribute "aria-label" label
        , Attr.class
            ("touch-target inline-flex items-center justify-center w-9 h-9 shrink-0 rounded-full border cursor-pointer transition-all "
                ++ (if model.baseLocked then
                        "bg-slate-800/80 border-white/15 text-slate-300 hover:bg-slate-700"

                    else
                        "bg-amber-500/20 border-amber-400 text-amber-300"
                   )
            )
        ]
        [ (if model.baseLocked then
            FeatherIcons.lock

           else
            FeatherIcons.unlock
          )
            |> FeatherIcons.withSize 15
            |> FeatherIcons.toHtml []
        ]


partsDrawerBody : Model -> BuilderTab -> Html Msg
partsDrawerBody model tab =
    let
        lang =
            model.language

        drawer =
            case tab of
                PlatesTilesTab ->
                    PlatesTilesDrawer

                SnotSlopesTab ->
                    SnotSlopesDrawer

                _ ->
                    BricksDrawer

        categories =
            Editor.categoriesForDrawer drawer

        query =
            String.toLower (String.trim model.catalogFilter)

        matches entry =
            String.isEmpty query
                || String.contains query (String.toLower entry.nameEn)
                || String.contains query (String.toLower entry.nameFi)
                || String.contains query (String.toLower entry.file)

        renderGroup cat =
            let
                filtered =
                    List.filter matches cat.parts
            in
            if List.isEmpty filtered then
                Nothing

            else
                Just
                    (div [ Attr.class "flex items-center gap-2 shrink-0" ]
                        [ span [ Attr.class "px-2 py-1 rounded-full bg-white/5 border border-white/10 text-[10px] font-bold uppercase tracking-wider text-slate-400 whitespace-nowrap" ]
                            [ text (T.tr lang cat.titleEn cat.titleFi) ]
                        , div [ Attr.class "flex items-center gap-2" ]
                            (List.map (partButton model) filtered)
                        ]
                    )

        visibleItems =
            if String.isEmpty query then
                List.filterMap renderGroup categories

            else
                List.filterMap renderGroup Editor.partCategories
    in
    div [ Attr.class "flex flex-col sm:flex-row sm:items-center gap-2 sm:gap-3 flex-1 min-h-0 overflow-hidden" ]
        [ colourGrid model
        , if model.catalogSearchOpen then
            div [ Attr.class "flex items-center gap-1.5 px-2.5 h-9 rounded-full bg-slate-950/80 border border-white/15 shrink-0" ]
                [ FeatherIcons.search |> FeatherIcons.withSize 13 |> FeatherIcons.toHtml [ Attr.class "text-slate-400" ]
                , input
                    [ Attr.type_ "text"
                    , Attr.value model.catalogFilter
                    , onInput CatalogFilterChanged
                    , Attr.placeholder (T.searchPartsPlaceholder lang)
                    , Attr.attribute "data-testid" "part-search-input"
                    , Attr.class "w-28 sm:w-40 bg-transparent text-xs text-white placeholder:text-slate-400 outline-none"
                    ]
                    []
                ]

          else
            text ""
        , div [ Attr.class "palette-scroll-x flex items-center gap-3 flex-1 min-w-0 overflow-x-auto py-0.5" ]
            (if List.isEmpty visibleItems then
                [ span [ Attr.class "text-xs text-slate-400 px-2" ]
                    [ text (T.tr lang "No matching parts." "Ei vastaavia paloja.") ]
                ]

             else
                visibleItems
            )
        ]


colourGrid : Model -> Html Msg
colourGrid model =
    div
        [ Attr.class "flex sm:grid sm:grid-cols-8 gap-2 sm:gap-1.5 shrink-0 p-1.5 rounded-2xl bg-slate-950/60 border border-white/10 overflow-x-auto palette-scroll-x sm:overflow-visible"
        , Attr.attribute "role" "listbox"
        , Attr.attribute "aria-label" (T.tr model.language "Colour" "Väri")
        ]
        (List.map (colourSwatch model) Editor.palette)


colourSwatch : Model -> Swatch -> Html Msg
colourSwatch model swatch =
    let
        c =
            Colors.resolveColor 0 swatch.code

        selected =
            model.colour == swatch.code

        bg =
            "rgba("
                ++ String.fromInt (round (c.r * 255))
                ++ ","
                ++ String.fromInt (round (c.g * 255))
                ++ ","
                ++ String.fromInt (round (c.b * 255))
                ++ ","
                ++ String.fromFloat c.alpha
                ++ ")"

        label =
            T.tr model.language swatch.nameEn swatch.nameFi
    in
    button
        [ Attr.type_ "button"
        , onClick (PickColour swatch.code)
        , Attr.title label
        , Attr.attribute "aria-label" label
        , Attr.attribute "aria-selected" (boolAttr selected)
        , Attr.style "background" bg
        , Attr.class
            ("w-7 h-7 sm:w-5 sm:h-5 shrink-0 rounded-full cursor-pointer transition-transform "
                ++ (if selected then
                        "ring-2 ring-brand-yellow scale-110 shadow-sm"

                    else
                        "ring-1 ring-white/30 hover:scale-105"
                   )
            )
        ]
        []


partButton : Model -> PartEntry -> Html Msg
partButton model entry =
    let
        label =
            T.tr model.language entry.nameEn entry.nameFi

        thumbUrl =
            Dict.get (PartCard.thumbnailKey entry.file model.colour) model.thumbnails

        focusedAttrs =
            if model.xboxConnected && entry.file == model.activePart then
                [ BuilderPad.cursorAttribute
                , Attr.style "outline" ("3px solid " ++ Brand.legoYellow)
                , Attr.style "outline-offset" "2px"
                , Attr.style "box-shadow" "0 0 12px rgba(250, 200, 10, 0.45)"
                ]

            else
                []
    in
    PartCard.compactView
        { imageUrl = thumbUrl
        , tooltip = label ++ " (" ++ entry.file ++ ")"
        , ariaLabel = label
        , badge = Nothing
        , onClick = Just (AddPart entry.file)
        , attributes = focusedAttrs
        }


templatesDrawerBody : Model -> Html Msg
templatesDrawerBody model =
    let
        lang =
            model.language

        totalTemplates =
            max 1 (List.length Templates.all)

        cursorIdx =
            modBy totalTemplates model.drawerCursor

        card idx tmpl =
            let
                titleText =
                    T.tr lang tmpl.nameEn tmpl.nameFi

                descText =
                    T.tr lang tmpl.descriptionEn tmpl.descriptionFi

                active =
                    model.templateId == Just tmpl.id

                cursorAttrs =
                    if model.xboxConnected && idx == cursorIdx then
                        [ BuilderPad.cursorAttribute
                        , Attr.style "outline" ("3px solid " ++ Brand.legoYellow)
                        , Attr.style "outline-offset" "2px"
                        , Attr.style "box-shadow" "0 0 12px rgba(250, 200, 10, 0.45)"
                        ]

                    else
                        []
            in
            button
                ([ Attr.type_ "button"
                 , onClick (ApplyTemplate tmpl)
                 , Attr.attribute "data-testid" ("template-card-" ++ tmpl.id)
                 , Attr.class
                    ("flex flex-col items-start gap-1.5 p-3 rounded-2xl border text-left cursor-pointer transition-all "
                        ++ (if active then
                                "bg-brand-yellow/15 border-brand-yellow text-white shadow-md"

                            else
                                "bg-slate-800/70 border-white/10 text-slate-100 hover:border-white/30 hover:bg-slate-800"
                           )
                    )
                 ]
                    ++ cursorAttrs
                )
                [ div [ Attr.class "flex items-center justify-between w-full gap-2" ]
                    [ span [ Attr.class "text-xs sm:text-sm font-extrabold truncate" ] [ text titleText ]
                    , span [ Attr.class "px-2 py-0.5 rounded-full bg-slate-950/70 text-[10px] font-mono font-bold text-sky-300 shrink-0" ]
                        [ text (T.heightUnit lang tmpl.heightPlates) ]
                    ]
                , p [ Attr.class "text-[11px] text-slate-300 leading-snug line-clamp-2" ] [ text descText ]
                , span [ Attr.class "text-[10px] text-slate-400 font-semibold" ]
                    [ text (T.categoryLabel lang tmpl.category ++ " • " ++ T.partCountShort lang tmpl.partCount) ]
                ]
    in
    div [ Attr.class "palette-scroll-y flex-1 overflow-y-auto pr-1" ]
        [ div [ Attr.class "grid grid-cols-1 sm:grid-cols-2 lg:grid-cols-3 gap-2" ]
            (List.indexedMap card Templates.all)
        ]


viewImportModal : Model -> Html Msg
viewImportModal model =
    let
        lang =
            model.language
    in
    Modal.loadBuildDialog
        { id = "city-load-build-dialog"
        , title = T.editorOpenTab lang
        , closeLabel = T.tr lang "Close" "Sulje"
        , onClose = CloseOverlayTab
        , controls =
            { layout = Modal.StackedPanel
            , pasteText = model.pasteText
            , pasteError = model.pasteError
            , placeholder = T.tr lang "#b/... link or LDraw text" "#b/...-linkki tai LDraw-teksti"
            , inputLabel = T.tr lang "Build link or LDraw text" "Rakennelman linkki tai LDraw-teksti"
            , submitLabel = T.pasteButtonLabel lang
            , pasteClipboardLabel = T.tr lang "Paste from clipboard" "Liitä leikepöydältä"
            , scanQrLabel = T.tr lang "Scan QR code" "Skannaa QR-koodi"
            , uploadFile = Just { label = T.uploadLdrawLabel lang, onUpload = UploadLdrawFile }
            , copyLink = Just { label = T.tr lang "Copy #b/... build link" "Kopioi #b/...-linkki", onCopy = CopyBuildLink }
            , hint = Just (T.pasteBuildHint lang)
            , onPasteTextChanged = PasteTextChanged
            , onSubmitPaste = SubmitPaste
            , onPasteFromClipboard = PasteFromClipboard
            , onOpenQrScanner = OpenQrScanner
            }
        }


viewLimitsModal : Model -> Bounds.DocumentBounds -> Html Msg
viewLimitsModal model measured =
    let
        lang =
            model.language

        doc =
            Core.getDocument model.studio

        validation =
            Bounds.validateDocument doc

        healthIssues =
            Health.check model.studio.viewport.partCache doc (baseplateIds doc)

        heightPct =
            min 100 (round (toFloat measured.heightPlates / toFloat Bounds.maxHeightPlates * 100))

        barColor =
            if measured.heightPlates > Bounds.maxHeightPlates then
                Brand.brandRed

            else if measured.heightPlates >= 28 then
                Brand.legoYellow

            else
                Brand.rainbowBrightLightBlue
    in
    modalOverlay model.xboxConnected
        (T.editorLimitsTab lang)
        [ div [ Attr.class "grid grid-cols-2 gap-2.5" ]
            [ div [ Attr.class "p-3 rounded-2xl bg-slate-800/75 border border-white/10" ]
                [ p [ Attr.class "text-xs font-semibold text-slate-300" ] [ text (T.editorHeightLabel lang measured.heightPlates) ]
                , div [ Attr.class "mt-2 h-2.5 rounded-full bg-slate-950 overflow-hidden" ]
                    [ div
                        [ Attr.class "h-full rounded-full transition-all duration-200"
                        , Attr.style "width" (String.fromInt heightPct ++ "%")
                        , Attr.style "background" barColor
                        ]
                        []
                    ]
                ]
            , div [ Attr.class "p-3 rounded-2xl bg-slate-800/75 border border-white/10" ]
                [ p [ Attr.class "text-xs font-semibold text-slate-300" ] [ text (T.editorPartsLabel lang measured.partCount) ]
                , p [ Attr.class "mt-1.5 text-[11px] font-mono text-slate-300" ]
                    [ text ("X: " ++ String.fromInt (round measured.minX) ++ ".." ++ String.fromInt (round measured.maxX) ++ " • Z: " ++ String.fromInt (round measured.minZ) ++ ".." ++ String.fromInt (round measured.maxZ)) ]
                ]
            ]
        , viewBrickValue model doc
        , viewLotTypePicker model
        , case validation of
            Ok _ ->
                p [ Attr.class "p-3 rounded-2xl bg-emerald-950/60 border border-emerald-500/40 text-xs text-emerald-300 font-semibold" ]
                    [ text (T.editorBoundsOk lang) ]

            Err issues ->
                div [ Attr.class "flex flex-col gap-1.5" ]
                    (List.map
                        (\iss ->
                            p [ Attr.class "p-2.5 rounded-xl bg-rose-950/60 border border-rose-500/40 text-xs text-rose-200 font-semibold" ]
                                [ text (T.boundsIssueText lang iss) ]
                        )
                        issues
                    )
        , div [ Attr.class "flex items-center justify-between gap-2 pt-1 text-xs text-slate-400" ]
            [ span []
                [ text
                    (T.tr lang
                        ("Connectivity check: " ++ String.fromInt (List.length healthIssues) ++ " loose/overlap notes.")
                        ("Kiinnitystarkistus: " ++ String.fromInt (List.length healthIssues) ++ " irrallista tai päällekkäistä huomautusta.")
                    )
                ]
            , if not (List.isEmpty model.tidyFixes) then
                button
                    [ Attr.type_ "button"
                    , onClick TidyUp
                    , Attr.class "inline-flex items-center gap-1.5 px-3 py-1.5 rounded-full bg-brand-yellow text-brand font-extrabold text-xs cursor-pointer shrink-0"
                    ]
                    ((if model.xboxConnected then
                        [ XboxHints.badgeSmall BtnA ]

                      else
                        []
                     )
                        ++ [ text (T.tidyUpLabel lang ++ " (" ++ String.fromInt (List.length model.tidyFixes) ++ ")") ]
                    )

              else
                text ""
            ]
        ]


{-| The lot's brick value, and what this edit adds or refunds compared to
the lot as it was opened.
-}
viewBrickValue : Model -> Document -> Html Msg
viewBrickValue model doc =
    let
        lang =
            model.language

        change =
            Economy.rebuildCost model.originalDocument doc

        rezone =
            rezoningCost model
    in
    div
        [ Attr.class "p-3 rounded-2xl bg-slate-800/75 border border-white/10 flex flex-col gap-1"
        , Attr.attribute "data-testid" "brick-value"
        ]
        [ div [ Attr.class "flex items-baseline justify-between gap-2" ]
            [ p [ Attr.class "text-xs font-semibold text-slate-300" ] [ text (T.brickValueHeading lang) ]
            , p [ Attr.class "text-sm font-mono font-extrabold text-brand-yellow" ]
                [ text (T.nupit lang (Economy.documentCost doc)) ]
            ]
        , if change.added == 0 && change.refund == 0 then
            text ""

          else
            p [ Attr.class "text-[11px] font-mono text-slate-300", Attr.attribute "data-testid" "brick-value-change" ]
                [ text (T.rebuildChangeLabel lang change.net) ]
        , if rezone > 0 then
            p [ Attr.class "text-[11px] font-mono text-amber-300", Attr.attribute "data-testid" "rezoning-fee-line" ]
                [ text (T.simRezoningFeeLabel lang rezone) ]

          else
            text ""
        , case model.budget of
            Just funds ->
                let
                    after =
                        funds - (change.net + rezone)
                in
                p
                    [ Attr.class
                        ("text-[11px] font-mono font-bold "
                            ++ (if after < 0 then
                                    "text-rose-300"

                                else
                                    "text-emerald-300"
                               )
                        )
                    , Attr.attribute "data-testid" "budget-after"
                    ]
                    [ text (T.simBudgetHeading lang ++ " " ++ T.nupit lang funds ++ " • " ++ T.simBudgetAfterLabel lang after) ]

            Nothing ->
                text ""
        , p [ Attr.class "text-[11px] text-slate-400 leading-snug" ] [ text (T.brickValueHint lang) ]
        ]


{-| Lot types offered in the editor; `Custom` stands for "detect on save".
-}
lotTypeChoices : List ElementCategory
lotTypeChoices =
    [ Residential, Commercial, Industrial, Road, Park, Waterfront, Civic, Custom ]


{-| How much the city is short for saving, in a Sim city.
-}
overBudget : Model -> Maybe Int
overBudget model =
    model.budget
        |> Maybe.andThen
            (\funds ->
                let
                    cost =
                        editCost model
                in
                if cost > 0 && cost > funds then
                    Just (cost - funds)

                else
                    Nothing
            )


lotTypeName : Language -> ElementCategory -> String
lotTypeName lang category =
    if category == Custom then
        T.lotTypeAutoLabel lang

    else
        T.categoryLabel lang category


viewLotTypePicker : Model -> Html Msg
viewLotTypePicker model =
    let
        lang =
            model.language

        chip category =
            let
                selected =
                    model.elementCategory == category

                label =
                    lotTypeName lang category
            in
            button
                [ Attr.type_ "button"
                , onClick (CategoryChanged category)
                , Attr.attribute "aria-pressed"
                    (if selected then
                        "true"

                     else
                        "false"
                    )
                , Attr.attribute "data-testid" ("lot-type-" ++ City.Types.categoryToString category)
                , Attr.class
                    ("px-2.5 py-1 rounded-full border text-[11px] font-bold cursor-pointer transition-all "
                        ++ (if selected then
                                "bg-brand-yellow border-brand-yellow text-brand"

                            else
                                "bg-white/5 border-white/15 text-slate-200 hover:bg-white/10"
                           )
                    )
                ]
                [ text label ]
    in
    div [ Attr.class "flex flex-col gap-1.5", Attr.attribute "data-testid" "lot-type-picker" ]
        [ p [ Attr.class "text-xs font-semibold text-slate-300" ] [ text (T.lotTypeHeading lang) ]
        , div [ Attr.class "flex flex-wrap gap-1.5" ] (List.map chip lotTypeChoices)
        , if model.elementCategory == Custom then
            p [ Attr.class "text-[11px] text-slate-400" ] [ text (T.lotTypeAutoHint lang) ]

          else
            text ""
        ]


modalOverlay : Bool -> String -> List (Html Msg) -> Html Msg
modalOverlay xboxConnected heading body =
    div
        [ Attr.class "fixed inset-0 z-40 flex items-center justify-center bg-black/55 backdrop-blur-sm p-4"
        , onClick CloseOverlayTab
        ]
        [ div
            [ Attr.class "w-full max-w-md p-5 rounded-3xl bg-slate-900/90 backdrop-blur-xl border border-white/15 shadow-2xl flex flex-col gap-3.5"
            , Html.Events.stopPropagationOn "click" (Decode.succeed ( NoOp, True ))
            ]
            [ div [ Attr.class "flex items-center justify-between" ]
                [ h3 [ Attr.class "text-sm font-extrabold text-white" ] [ text heading ]
                , button
                    [ Attr.type_ "button"
                    , onClick CloseOverlayTab
                    , Attr.class "touch-target w-8 h-8 flex items-center justify-center rounded-full bg-white/10 text-slate-300 cursor-pointer hover:bg-white/20"
                    ]
                    [ XboxHints.smallHintOrIcon xboxConnected BtnB (FeatherIcons.x |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml []) ]
                ]
            , div [ Attr.class "flex flex-col gap-3" ] body
            ]
        ]


boolAttr : Bool -> String
boolAttr on =
    if on then
        "true"

    else
        "false"


px : Int -> String
px n =
    String.fromInt n ++ "px"


{-| Money the city has for this edit: `Just` in a Sim city, where saving is
refused when the edit costs more; `Nothing` in free build.
-}
setBudget : Maybe Int -> Model -> Model
setBudget budget model =
    { model | budget = budget }


{-| Configure Sim budget and optional rezoning fee context when opening the editor.
-}
setSimContext : { budget : Maybe Int, wasBuilt : Bool, rezoningFee : Int } -> Model -> Model
setSimContext ctx model =
    { model
        | budget = ctx.budget
        , wasBuilt = ctx.wasBuilt
        , rezoningFee = ctx.rezoningFee
    }


{-| Fixed rezoning fee owed if the player changes a built lot's category.
-}
rezoningCost : Model -> Int
rezoningCost model =
    if model.wasBuilt && model.rezoningFee > 0 && model.elementCategory /= model.originalCategory then
        model.rezoningFee

    else
        0


{-| Net cost of saving the current edit, compared to the lot as opened, plus
any rezoning fee.
-}
editCost : Model -> Int
editCost model =
    (Economy.rebuildCost model.originalDocument (Core.getDocument model.studio)).net + rezoningCost model


{-| Record whether an Xbox controller is connected so the UI can replace icons
with Xbox button hints and focus outlines.
-}
setXboxConnected : Bool -> Model -> Model
setXboxConnected connected model =
    { model | xboxConnected = connected }


{-| Smoothly orbit the 3D builder camera from the Xbox Right Stick, zoom it
with the analog `LT` / `RT` triggers while a part drawer is open and nothing
movable is selected (with a selection they raise and lower it, see
`handleGamepad`), and
repeat held `Left Stick` / `D-Pad` directions (see `Game.BuilderPad`).
-}
tickGamepad : Float -> Gamepad.State -> Model -> ( Model, Cmd Msg )
tickGamepad dtSec pad model =
    if not pad.connected then
        ( { model | gamepadRepeat = Nothing, yButton = BuilderPad.yIdle }, Cmd.none )

    else
        let
            yawDelta : Float
            yawDelta =
                if abs pad.rightX >= 0.05 then
                    pad.rightX * dtSec * 2.4

                else
                    0

            pitchDelta : Float
            pitchDelta =
                if abs pad.rightY >= 0.05 then
                    -pad.rightY * dtSec * 1.8

                else
                    0

            -- LT / RT raise and lower a movable selection (`handleGamepad`);
            -- with nothing selected, or only the locked base, they zoom.
            canZoom : Bool
            canZoom =
                isPartDrawerTab model.activeTab && not (Core.hasSelection model.studio && not (baseSelected model))

            ltEff : Float
            ltEff =
                if canZoom && pad.lt > 0.08 then
                    pad.lt

                else
                    0

            rtEff : Float
            rtEff =
                if canZoom && pad.rt > 0.08 then
                    pad.rt

                else
                    0

            zoomAxis : Float
            zoomAxis =
                ltEff - rtEff

            zoomRatio : Float
            zoomRatio =
                if abs zoomAxis > 0.001 then
                    e ^ (zoomAxis * dtSec * 1.4)

                else
                    0

            camModel : Model
            camModel =
                if yawDelta /= 0 || pitchDelta /= 0 || zoomRatio /= 0 then
                    { model | studio = Core.orbitCamera yawDelta pitchDelta zoomRatio model.studio }

                else
                    model

            ( nextRepeat, stepDir ) =
                BuilderPad.tick dtSec pad camModel.gamepadRepeat

            repeated : Model
            repeated =
                { camModel | gamepadRepeat = nextRepeat }
        in
        case stepDir of
            Just ( src, dir ) ->
                let
                    -- A direction step only moves a cursor, cycles the part or
                    -- colour, or nudges the selection: its Outcome is always
                    -- `Stay` (guarded in GamepadTest), so dropping it is safe.
                    ( stepped, cmd, _ ) =
                        applyDirectionStep src dir repeated
                in
                ( stepped, cmd )

            Nothing ->
                ( repeated, Cmd.none )


{-| Columns of the template card grid (`grid-cols-1 sm:grid-cols-2
lg:grid-cols-3` in `templatesDrawerBody`), so `Up` / `Down` move a row.
-}
templateCols : Model -> Int
templateCols model =
    if model.width >= 1024 then
        3

    else if model.width >= 640 then
        2

    else
        1


{-| The parts of the drawer behind the active part tab.
-}
drawerEntriesForTab : Model -> List PartEntry
drawerEntriesForTab model =
    let
        drawer : PartDrawer
        drawer =
            case model.activeTab of
                PlatesTilesTab ->
                    Editor.PlatesTilesDrawer

                SnotSlopesTab ->
                    Editor.SnotSlopesDrawer

                _ ->
                    Editor.BricksDrawer
    in
    Editor.categoriesForDrawer drawer |> List.concatMap .parts


{-| Step the active part through the open drawer (wrapping), naming it in the
notice.
-}
cycleActivePart : Int -> Model -> ( Model, Cmd Msg, Outcome )
cycleActivePart dir m =
    let
        entries : List PartEntry
        entries =
            drawerEntriesForTab m

        count : Int
        count =
            List.length entries

        curIdx : Int
        curIdx =
            entries
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, entry ) -> entry.file == m.activePart)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0

        nextEntry : Maybe PartEntry
        nextEntry =
            entries
                |> List.drop (modBy (max 1 count) (curIdx + dir))
                |> List.head

        nextFile : String
        nextFile =
            Maybe.map .file nextEntry |> Maybe.withDefault m.activePart

        partLabel : String
        partLabel =
            Maybe.map (\entry -> T.tr m.language entry.nameEn entry.nameFi) nextEntry
                |> Maybe.withDefault nextFile
    in
    ( { m | activePart = nextFile, notice = Just partLabel }, Cmd.none, Stay )


{-| Step the brick colour through the palette (wrapping).
-}
cycleColour : Int -> Model -> ( Model, Cmd Msg, Outcome )
cycleColour dir m =
    let
        codes : List Int
        codes =
            List.map .code Editor.palette

        count : Int
        count =
            List.length codes

        curIdx : Int
        curIdx =
            codes
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, c ) -> c == m.colour)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0

        nextCode : Int
        nextCode =
            codes
                |> List.drop (modBy (max 1 count) (curIdx + dir))
                |> List.head
                |> Maybe.withDefault m.colour
    in
    update (PickColour nextCode) m


{-| Move the selection one step (`stepSize`) in a camera-relative direction.
-}
nudgeSelection : StudioShortcuts.NudgeDirection -> Model -> ( Model, Cmd Msg, Outcome )
nudgeSelection dir m =
    let
        beforeDoc : Document
        beforeDoc =
            Core.getDocument m.studio

        ( moved, cmd ) =
            runCore (MoveMode.moveSelected m.stepSize dir) m

        afterDoc : Document
        afterDoc =
            Core.getDocument moved.studio
    in
    if afterDoc /= beforeDoc then
        ( withTidy moved, cmd, Stay )

    else
        ( moved, cmd, Stay )


{-| One `Left Stick` / `D-Pad` step, from a fresh press (`handleGamepad`) or a
held repeat (`tickGamepad`). The template drawer walks its card grid row by
row; part drawers cycle the part (`D-Pad` left/right) and colour (`D-Pad`
up/down), and the stick nudges the selection, or cycles like the `D-Pad`
when nothing (or only the locked base) is selected. The overlay tabs ignore
directions.
-}
applyDirectionStep : RepeatSource -> RepeatDir -> Model -> ( Model, Cmd Msg, Outcome )
applyDirectionStep source dir model =
    case model.activeTab of
        TemplatesTab ->
            ( { model | drawerCursor = BuilderPad.gridMove (templateCols model) [ List.length Templates.all ] dir model.drawerCursor }
            , Cmd.none
            , Stay
            )

        ImportBuildTab ->
            ( model, Cmd.none, Stay )

        LimitsTab ->
            ( model, Cmd.none, Stay )

        _ ->
            let
                canNudge : Bool
                canNudge =
                    source == FromStick && Core.hasSelection model.studio && not (baseSelected model)
            in
            if canNudge then
                nudgeSelection (BuilderPad.directionToNudge dir) model

            else
                case dir of
                    RepeatLeft ->
                        cycleActivePart -1 model

                    RepeatRight ->
                        cycleActivePart 1 model

                    RepeatUp ->
                        cycleColour -1 model

                    RepeatDown ->
                        cycleColour 1 model


{-| Handle discrete Xbox controller button and stick-flick events across all
builder tabs, part drawers, template drawer, and overlay modals.
-}
handleGamepad : Gamepad.State -> Gamepad.Edges -> Model -> ( Model, Cmd Msg, Outcome )
handleGamepad pad edges model =
    let
        stay m =
            ( m, Cmd.none, Stay )

        directionPress m =
            case BuilderPad.edgeDirection edges of
                Just ( src, dir ) ->
                    let
                        ( next, cmd, outcome ) =
                            applyDirectionStep src dir m
                    in
                    ( { next | gamepadRepeat = BuilderPad.arm ( src, dir ) }, cmd, outcome )

                Nothing ->
                    stay m

        tabOrder =
            [ BricksTab, PlatesTilesTab, SnotSlopesTab, TemplatesTab, ImportBuildTab, LimitsTab ]

        cycleTab dir m =
            let
                nextTab =
                    BuilderPad.cycleTab tabOrder m.activeTab dir
            in
            update (SelectTab nextTab) { m | drawerCursor = 0, gamepadRepeat = Nothing }

        cycleStepSize m =
            let
                nextSize =
                    Step.cycle m.stepSize

                stepText =
                    case nextSize of
                        Stud ->
                            T.tr m.language "Step: 1 stud" "Askel: 1 nuppi"

                        HalfStud ->
                            T.tr m.language "Step: ½ stud" "Askel: ½ nuppi"

                        Bit ->
                            T.tr m.language "Step: fine" "Askel: hieno"
            in
            stay
                { m
                    | stepSize = nextSize
                    , studio = Core.setFineMove (nextSize == Bit) m.studio
                    , notice = Just stepText
                }

        onBase =
            baseSelected model

        hasMovableSelection =
            Core.hasSelection model.studio && not onBase

        ( releasedY, shouldTapTurn ) =
            BuilderPad.releaseY pad.y model.yButton

        yUpdated =
            { model | yButton = releasedY }
    in
    if Snapshot.isOpen model.snapshot then
        if edges.b then
            update (SnapshotMsg Snapshot.Close) model

        else
            stay model

    else if edges.start then
        update Finish yUpdated

    else if edges.lb then
        cycleTab -1 yUpdated

    else if edges.rb then
        cycleTab 1 yUpdated

    else
        case model.activeTab of
            ImportBuildTab ->
                if edges.b then
                    update CloseOverlayTab { yUpdated | gamepadRepeat = Nothing }

                else if edges.x then
                    update CopyBuildLink yUpdated

                else if edges.y then
                    update UploadLdrawFile yUpdated

                else
                    stay yUpdated

            LimitsTab ->
                if edges.b then
                    update CloseOverlayTab { yUpdated | gamepadRepeat = Nothing }

                else if edges.a && not (List.isEmpty model.tidyFixes) then
                    update TidyUp yUpdated

                else
                    stay yUpdated

            TemplatesTab ->
                let
                    total =
                        List.length Templates.all
                in
                if edges.b then
                    update CloseOverlayTab { yUpdated | gamepadRepeat = Nothing }

                else if edges.a then
                    case Templates.all |> List.drop (modBy (max 1 total) model.drawerCursor) |> List.head of
                        Just tmpl ->
                            update (ApplyTemplate tmpl) { yUpdated | gamepadRepeat = Nothing }

                        Nothing ->
                            stay yUpdated

                else
                    directionPress yUpdated

            _ ->
                if edges.back then
                    update Undo yUpdated

                else if edges.r3 then
                    update FitView yUpdated

                else if edges.l3 then
                    cycleStepSize yUpdated

                else if edges.a then
                    update (AddPart model.activePart) yUpdated

                else if edges.b then
                    if model.moveMode /= Nothing then
                        update CloseMoveMode yUpdated

                    else if Core.hasSelection model.studio then
                        update (StudioMsg (Core.Select Set.empty)) yUpdated

                    else
                        update Cancel yUpdated

                else if edges.y then
                    if hasMovableSelection || not (List.isEmpty model.tidyFixes) then
                        stay { model | yButton = BuilderPad.pressY }

                    else
                        stay { model | yButton = BuilderPad.yIdle }

                else if pad.y && hasMovableSelection then
                    case BuilderPad.edgeDirection edges of
                        Just ( _, dir ) ->
                            update (Turn (BuilderPad.yChordTurn dir))
                                { model
                                    | yButton = BuilderPad.markYChord model.yButton
                                    , gamepadRepeat = Nothing
                                }

                        Nothing ->
                            stay model

                else if shouldTapTurn then
                    if hasMovableSelection then
                        update (Turn TurnRight) yUpdated

                    else if not (List.isEmpty model.tidyFixes) then
                        update TidyUp yUpdated

                    else
                        stay yUpdated

                else if edges.x then
                    if hasMovableSelection then
                        update DeleteSelected yUpdated

                    else
                        stay yUpdated

                else if edges.rt then
                    if hasMovableSelection then
                        update Raise yUpdated

                    else
                        stay yUpdated

                else if edges.lt then
                    if hasMovableSelection then
                        update Lower yUpdated

                    else
                        stay yUpdated

                else
                    directionPress yUpdated
