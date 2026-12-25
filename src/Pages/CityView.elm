module Pages.CityView exposing
    ( Actions
    , CameraMode(..)
    , CityMenuModal(..)
    , viewCity
    )

{-| Top-level City View HUD and 3D diorama workspace (`Pages.CityView`).

Displays the full-screen 3D interactive city (`City.Render`) framed by light,
frosted-glass overlays:

  - Clean top HUD with Main Menu button, editable city name, live stat pill
    (Population, Buildings, Green Space, Score), collab status pill, and menu.
  - Minimal bottom-center floating action bar with segmented camera mode
    toggles (Orbit / Walk / Top-down), reset view, and quick lot actions.
  - Compact floating Lot Inspector card with coordinate badge, category icon &
    pill, part count, primary "Build / Edit Element" CTA, Rotate/Copy/Paste/Clear
    quick actions, and an expandable 9-template quick-stamp drawer.
  - Unified frosted modal overlay for City Layout/JSON/MPD Export-Import and
    collaborative Room Sharing with QR invite code.

-}

import City.Economy as Economy
import City.I18n as T
import City.Mesh exposing (MeshCache)
import City.Render as Render
import City.Sim as Sim
import City.Templates as Templates exposing (Template)
import City.Types exposing (CityGrid, CityRoom, CityStats, ElementCategory(..), GameMode(..), LotCoord, LotElement, RoomConnection(..), RoomRole(..), SimOverlay(..), SimSpeed(..), SimState)
import City.Zones as Zones
import DesignTokens.Colors as Brand
import Dict
import FeatherIcons
import Game.BuilderPad as BuilderPad
import Game.QrShare as QrShare
import Game.Quality exposing (QualityTier)
import Game.XboxHints as XboxHints exposing (Button(..))
import Html exposing (Html, button, div, img, input, p, span, text)
import Html.Attributes as Attr
import Html.Events exposing (onClick, onInput)
import Html.Lazy as Lazy
import I18n exposing (Language(..))
import Json.Decode as Decode
import Pages.MainMenu as MainMenu
import QRCode
import Render.Camera as Camera exposing (Camera, Navigation(..))
import Set
import Studio.Snapshot as Snapshot
import Svg
import Svg.Attributes as SvgAttr
import UI.Button as Button
import UI.CameraGlobe as CameraGlobe
import UI.Icon as Icon


{-| Optional open modal/panel in the City View overlay.
-}
type CityMenuModal
    = NoModal
    | CollabModal
    | CityFileModal
    | SimHistoryModal


{-| Camera viewing mode selectable from the bottom-center action bar.
-}
type CameraMode
    = OrbitMode
    | WalkMode
    | TopDownMode


{-| Callbacks from `Pages.CityView` back to `Main`.
-}
type alias Actions msg =
    { onOpenMainMenu : msg
    , onCityNameChanged : String -> msg
    , onResizeGrid : Int -> msg
    , onPointerDown : Int -> Float -> Float -> Int -> Bool -> msg
    , onPointerMove : Int -> Float -> Float -> msg
    , onPointerUp : Int -> Float -> Float -> msg
    , onPointerCancel : Int -> msg
    , onDoubleClick : Float -> Float -> msg
    , onWheel : Float -> msg
    , onGlobePress : ( Float, Float ) -> msg
    , onGlobeMove : ( Float, Float ) -> msg
    , onGlobeRelease : msg
    , onGlobeZoom : Float -> msg
    , onGlobeZoomDone : msg
    , onGlobeReset : msg
    , onSetCameraMode : CameraMode -> msg
    , onEditSelectedLot : msg
    , onRotateSelectedLot : msg
    , onCopySelectedLot : msg
    , onPasteSelectedLot : msg
    , onClearSelectedLot : msg
    , onStampTemplate : Template -> msg
    , onToggleLotTemplates : msg
    , onDeselectLot : msg
    , onToggleModal : CityMenuModal -> msg
    , onHostRoom : msg
    , onJoinRoom : msg
    , onLeaveRoom : msg
    , onRoomCodeInput : String -> msg
    , onCopyRoomLink : msg
    , onLoadStarterCity : msg
    , onNewEmptyCity : msg
    , onExportMpd : msg
    , onExportJson : msg
    , onImportJson : msg
    , onToggleLanguage : msg
    , onToggleMute : msg
    , onNoOp : msg
    , onSetSimSpeed : SimSpeed -> msg
    , onCycleSimOverlay : msg
    , onTakeSimLoan : msg
    , onToggleSimMenu : msg
    , onOpenSnapshot : msg
    , onSnapshotMsg : Snapshot.Msg -> msg
    }


{-| Render the interactive 3D City View and HUD overlays.
-}
viewCity :
    { city : CityGrid
    , stats : CityStats
    , meshes : MeshCache
    , camera : Camera
    , selectedLot : Maybe LotCoord
    , hoveredLot : Maybe LotCoord
    , clipboard : Maybe LotElement
    , showLotTemplates : Bool
    , room : CityRoom
    , roomCodeInput : String
    , openModal : CityMenuModal
    , toast : Maybe String
    , audioMuted : Bool
    , language : Language
    , baseUrl : String
    , time : Float
    , width : Int
    , height : Int
    , quality : QualityTier
    , renderScale : Float
    , devicePixelRatio : Float
    , xboxConnected : Bool
    , templateCursor : Int
    , modalCursor : Int
    , simOverlay : SimOverlay
    , simMenuOpen : Bool
    , snapshot : Snapshot.Model
    , actions : Actions msg
    }
    -> Html msg
viewCity cfg =
    let
        activeMode =
            if cfg.camera.navigation == Walk then
                WalkMode

            else if Render.isTopDownCamera cfg.camera then
                TopDownMode

            else
                OrbitMode

        isGuest =
            cfg.room.role == RoomGuest

        cameraOpen =
            Snapshot.isOpen cfg.snapshot

        hideForCamera node =
            if cameraOpen then
                text ""

            else
                node
    in
    div
        [ Attr.class "hud-scope fixed inset-0 overflow-hidden bg-brand text-white font-sans select-none"
        , Attr.attribute "data-testid" "city-view-page"
        ]
        [ Render.renderCityCanvas
            { city = cfg.city
            , meshes = cfg.meshes
            , camera = cfg.camera
            , selectedLot =
                if cameraOpen then
                    Nothing

                else
                    cfg.selectedLot
            , hoveredLot =
                if cameraOpen then
                    Nothing

                else
                    cfg.hoveredLot
            , peers =
                if cameraOpen then
                    []

                else
                    cfg.room.peers
            , mySlot = cfg.room.mySlot
            , warnLots =
                if cameraOpen then
                    []

                else
                    noRoadLots cfg.city
            , overlay =
                if cameraOpen then
                    NoOverlay

                else
                    cfg.simOverlay
            , time = cfg.time
            , width = cfg.width
            , height = cfg.height
            , quality = cfg.quality
            , renderScale = cfg.renderScale
            , devicePixelRatio = cfg.devicePixelRatio
            , onPointerDown = cfg.actions.onPointerDown
            , onPointerMove = cfg.actions.onPointerMove
            , onPointerUp = cfg.actions.onPointerUp
            , onPointerCancel = cfg.actions.onPointerCancel
            , onDoubleClick = cfg.actions.onDoubleClick
            , onWheel = cfg.actions.onWheel
            }
        , hideForCamera (topHud cfg.city.cityName cfg.city.mode isGuest cfg.simOverlay cfg.simMenuOpen cfg.room cfg.stats cfg.audioMuted cfg.language cfg.xboxConnected cfg.actions)
        , hideForCamera (Lazy.lazy3 walkBanner cfg.language (cfg.camera.navigation == Walk) cfg.xboxConnected)
        , hideForCamera (Lazy.lazy toastView cfg.toast)
        , hideForCamera
            (case cfg.selectedLot of
                Just coord ->
                    lotInspectorCard cfg.city coord (cfg.clipboard /= Nothing) cfg.showLotTemplates cfg.room cfg.language cfg.xboxConnected cfg.templateCursor cfg.actions

                Nothing ->
                    text ""
            )
        , hideForCamera (bottomActionBar activeMode cfg.city cfg.selectedLot (cfg.clipboard /= Nothing) cfg.language cfg.xboxConnected cfg.actions)
        , hideForCamera (Lazy.lazy3 cameraGlobeCorner cfg.language cfg.camera cfg.actions)
        , hideForCamera
            (case cfg.openModal of
                NoModal ->
                    text ""

                SimHistoryModal ->
                    case cfg.city.mode of
                        Sim state ->
                            simHistoryModal cfg.language cfg.city state cfg.xboxConnected cfg.actions

                        Sandbox ->
                            text ""

                modalTab ->
                    cityMenuOverlay
                        { city = cfg.city
                        , stats = cfg.stats
                        , room = cfg.room
                        , roomCodeInput = cfg.roomCodeInput
                        , language = cfg.language
                        , baseUrl = cfg.baseUrl
                        , xboxConnected = cfg.xboxConnected
                        , modalCursor = cfg.modalCursor
                        , actions = cfg.actions
                        }
                        modalTab
            )
        , hideForCamera
            (case cfg.city.mode of
                Sim state ->
                    if state.rules.bankruptcy && state.bankrupt then
                        simBankruptcyModal cfg.language cfg.city state isGuest cfg.actions

                    else
                        text ""

                Sandbox ->
                    text ""
            )
        , Html.map cfg.actions.onSnapshotMsg
            (Snapshot.view cfg.language { width = cfg.width, height = cfg.height } cfg.snapshot)
        ]


cursorOutlineAttrs : Bool -> List (Html.Attribute msg)
cursorOutlineAttrs active =
    if active then
        [ Attr.style "outline" ("3px solid " ++ Brand.legoYellow)
        , Attr.style "outline-offset" "2px"
        , Attr.style "box-shadow" "0 0 14px rgba(250, 200, 10, 0.55)"
        ]

    else
        []


topHud :
    String
    -> GameMode
    -> Bool
    -> SimOverlay
    -> Bool
    -> CityRoom
    -> CityStats
    -> Bool
    -> Language
    -> Bool
    -> Actions msg
    -> Html msg
topHud cityName mode isGuest simOverlay simMenuOpen room stats audioMuted lang xboxConnected actions =
    let
        isCollab =
            room.role /= LocalSolo

        roomBadgeLabel =
            case room.status of
                Connected ->
                    room.roomId

                Connecting ->
                    T.connectingLabel lang

                _ ->
                    if isCollab then
                        T.hostOfflineBadge lang

                    else
                        T.roomHeading lang

        collabButtonClass =
            if not isCollab then
                "bg-slate-900/80 border-white/15 text-brand-yellow hover:border-brand-yellow/60"

            else
                case room.status of
                    Connected ->
                        "bg-emerald-600/85 border-emerald-300/60 text-white"

                    Connecting ->
                        "bg-amber-600/85 border-amber-300/60 text-white"

                    _ ->
                        "bg-rose-900/80 border-rose-400/60 text-rose-200"

        collabTooltip =
            if isCollab && room.status /= Connected then
                T.offlineSaveNotice lang

            else
                T.roomSharingTab lang

        collabDotClass =
            case room.status of
                Connected ->
                    "w-2 h-2 rounded-full bg-emerald-200 animate-pulse shrink-0"

                Connecting ->
                    "w-2 h-2 rounded-full bg-amber-200 animate-pulse shrink-0"

                _ ->
                    "w-2 h-2 rounded-full bg-rose-400 shrink-0"
    in
    div
        [ Attr.class
            ("absolute top-0 left-0 right-0 flex flex-wrap items-center justify-between gap-2 p-2.5 sm:p-3 pointer-events-none "
                ++ (if simMenuOpen then
                        "z-30"

                    else
                        "z-20"
                   )
            )
        , Attr.attribute "data-testid" "city-top-hud"
        ]
        [ div [ Attr.class "pointer-events-auto order-1 inline-flex items-center gap-2 h-10 px-2.5 rounded-full bg-slate-900/80 backdrop-blur-md border border-white/15 shadow-lg min-w-0" ]
            [ button
                [ Attr.type_ "button"
                , onClick actions.onOpenMainMenu
                , Attr.attribute "data-testid" "nav-menu-button"
                , Attr.title (T.menuButton lang)
                , Attr.attribute "aria-label" (T.menuButton lang)
                , Attr.class "touch-target inline-flex items-center gap-1.5 h-8 px-2.5 rounded-full bg-white/10 hover:bg-brand-yellow hover:text-brand text-xs font-extrabold text-white cursor-pointer transition-colors shrink-0"
                ]
                [ XboxHints.smallHintOrIcon xboxConnected BtnView (img [ Attr.src "/favicon.svg", Attr.alt "", Attr.class "w-4 h-4 rounded-full shrink-0" ] [])
                , span [ Attr.class "hidden sm:inline" ] [ text (T.menuButton lang) ]
                ]
            , input
                [ Attr.type_ "text"
                , Attr.value cityName
                , onInput actions.onCityNameChanged
                , Attr.attribute "aria-label" (T.cityNameLabel lang)
                , Attr.attribute "data-testid" "city-name-input"
                , Attr.class "w-24 sm:w-36 bg-transparent border-b border-transparent focus:border-brand-yellow hover:border-white/25 outline-none text-xs sm:text-sm font-extrabold text-white truncate"
                ]
                []
            , span [ Attr.class "text-slate-400 hidden sm:inline shrink-0" ]
                [ FeatherIcons.edit |> FeatherIcons.withSize 12 |> FeatherIcons.toHtml [] ]
            ]
        , statsPill lang mode isGuest simOverlay simMenuOpen stats actions
        , div [ Attr.class "pointer-events-auto order-2 lg:order-3 flex items-center gap-1.5" ]
            [ button
                [ Attr.type_ "button"
                , onClick (actions.onToggleModal CollabModal)
                , Attr.attribute "data-testid" "collab-modal-button"
                , Attr.title collabTooltip
                , Attr.attribute "aria-label" collabTooltip
                , Attr.class
                    ("touch-target inline-flex items-center gap-1.5 h-10 px-3 rounded-full border backdrop-blur-md text-xs font-extrabold cursor-pointer shadow-lg transition-all "
                        ++ collabButtonClass
                    )
                ]
                [ if isCollab then
                    span [ Attr.class collabDotClass ] []

                  else
                    FeatherIcons.users |> FeatherIcons.withSize 15 |> FeatherIcons.toHtml []
                , span
                    [ Attr.class
                        (if isCollab && room.status /= Connected then
                            "inline"

                         else
                            "hidden sm:tall:inline"
                        )
                    ]
                    [ text roomBadgeLabel ]
                , if isCollab then
                    span [ Attr.class "px-1.5 py-0.5 rounded-full bg-black/30 text-[10px] font-mono tabular-nums" ]
                        [ text (String.fromInt (List.length room.peers)) ]

                  else
                    text ""
                ]
            , button
                [ Attr.type_ "button"
                , onClick (actions.onToggleModal CityFileModal)
                , Attr.attribute "data-testid" "city-menu-button"
                , Attr.title (T.cityFilesTab lang)
                , Attr.attribute "aria-label" (T.cityFilesTab lang)
                , Attr.class "touch-target inline-flex items-center gap-1.5 h-10 px-3 rounded-full bg-slate-900/80 backdrop-blur-md border border-white/15 text-xs font-bold text-white cursor-pointer shadow-lg hover:border-white/40"
                ]
                [ XboxHints.smallHintOrIcon xboxConnected BtnStart (FeatherIcons.sliders |> FeatherIcons.withSize 15 |> FeatherIcons.toHtml [])
                , span [ Attr.class "hidden sm:tall:inline" ] [ text (T.tr lang "City" "Kaupunki") ]
                ]
            , div [ Attr.class "inline-flex items-center gap-0.5 p-1 rounded-full bg-slate-900/80 backdrop-blur-md border border-white/15 shadow-lg" ]
                [ button
                    [ Attr.type_ "button"
                    , onClick actions.onToggleLanguage
                    , Attr.attribute "data-testid" "language-toggle-button"
                    , Attr.title (T.tr lang "Switch language to Finnish" "Vaihda kieleksi englanti")
                    , Attr.attribute "aria-label" (T.tr lang "Switch language" "Vaihda kieli")
                    , Attr.class "touch-target hidden sm:inline-flex items-center h-8 px-2.5 rounded-full text-xs font-black text-slate-200 cursor-pointer hover:text-brand-yellow hover:bg-white/10 transition-colors"
                    ]
                    [ text
                        (case lang of
                            Fi ->
                                "EN"

                            En ->
                                "FI"
                        )
                    ]
                , button
                    [ Attr.type_ "button"
                    , onClick actions.onToggleMute
                    , Attr.attribute "data-testid" "mute-toggle-button"
                    , Attr.title (T.muteLabel lang audioMuted)
                    , Attr.attribute "aria-label" (T.muteLabel lang audioMuted)
                    , Attr.class "touch-target w-8 h-8 flex items-center justify-center rounded-full text-slate-200 cursor-pointer hover:text-brand-yellow hover:bg-white/10 transition-colors"
                    ]
                    [ XboxHints.smallHintOrIcon xboxConnected
                        BtnL3
                        ((if audioMuted then
                            FeatherIcons.volumeX

                          else
                            FeatherIcons.volume2
                         )
                            |> FeatherIcons.withSize 15
                            |> FeatherIcons.toHtml []
                        )
                    ]
                ]
            ]
        ]


statsPill : Language -> GameMode -> Bool -> SimOverlay -> Bool -> City.Types.CityStats -> Actions msg -> Html msg
statsPill lang mode isGuest simOverlay simMenuOpen stats actions =
    let
        statItem extraClass icon colorHex label value testId =
            div
                [ Attr.class ("items-center gap-1.5 " ++ extraClass)
                , Attr.title (label ++ ": " ++ value)
                , Attr.attribute "aria-label" (label ++ ": " ++ value)
                , Attr.attribute "data-testid" testId
                ]
                [ span [ Attr.style "color" colorHex, Attr.class "shrink-0" ]
                    [ icon |> FeatherIcons.withSize 13 |> FeatherIcons.toHtml [] ]
                , span [ Attr.class "hidden xl:inline text-slate-300 font-medium" ] [ text label ]
                , span [ Attr.class "font-mono font-bold tabular-nums text-white" ] [ text value ]
                ]

        divider extraClass =
            span [ Attr.class ("w-px h-3.5 bg-white/15 shrink-0 " ++ extraClass) ] []

        isSimMode =
            case mode of
                Sim _ ->
                    True

                Sandbox ->
                    False

        secondaryClass =
            if isSimMode then
                "hidden sm:inline-flex"

            else
                "inline-flex"

        secondaryDividerClass =
            if isSimMode then
                "hidden sm:block"

            else
                "block"
    in
    div
        [ Attr.class "pointer-events-auto order-3 lg:order-2 w-full lg:w-auto sm:short:order-2 sm:short:w-auto flex justify-center lg:justify-start"
        ]
        [ div [ Attr.class "relative inline-flex flex-col items-center" ]
            [ div
                [ Attr.class "inline-flex items-center gap-2 sm:gap-3 h-9 sm:h-10 pl-3.5 pr-1.5 rounded-full bg-slate-900/80 backdrop-blur-md border border-white/15 shadow-lg text-xs"
                , Attr.attribute "data-testid" "city-stats-bar"
                ]
                ([ statItem "inline-flex" FeatherIcons.users Brand.rainbowBrightLightBlue (T.statPopulation lang) (String.fromInt stats.population) "stat-population"
                 , divider secondaryDividerClass
                 , statItem secondaryClass FeatherIcons.home Brand.legoYellow (T.statBuildings lang) (String.fromInt stats.buildings) "stat-buildings"
                 , divider ""
                 , statItem "inline-flex" FeatherIcons.sun Brand.rainbowMediumGreen (T.statGreen lang) (String.fromInt stats.parks ++ "%") "stat-green"
                 , divider secondaryDividerClass
                 , statItem secondaryClass FeatherIcons.award Brand.rainbowLightOrange (T.statScore lang) (String.fromInt stats.score) "stat-score"
                 ]
                    ++ (case mode of
                            Sim state ->
                                let
                                    funds =
                                        T.nupit lang state.funds

                                    inDebt =
                                        state.rules.bankruptcy && state.monthsInDebt > 0 && not state.bankrupt

                                    toggleLabel =
                                        T.simMenuToggleLabel lang simMenuOpen
                                in
                                [ divider ""
                                , span
                                    [ Attr.class
                                        ("inline-flex items-center gap-1 font-mono font-bold tabular-nums "
                                            ++ (if state.funds < 0 then
                                                    "text-rose-300"

                                                else
                                                    "text-brand-yellow"
                                               )
                                        )
                                    , Attr.title (T.simFundsLabel lang ++ ": " ++ funds)
                                    , Attr.attribute "aria-label" (T.simFundsLabel lang ++ ": " ++ funds)
                                    , Attr.attribute "data-testid" "sim-funds"
                                    ]
                                    [ FeatherIcons.disc |> FeatherIcons.withSize 13 |> FeatherIcons.toHtml []
                                    , span [] [ text (String.fromInt state.funds) ]
                                    , if state.speed == Paused then
                                        span [ Attr.class "text-slate-300" ]
                                            [ FeatherIcons.pause |> FeatherIcons.withSize 11 |> FeatherIcons.toHtml [] ]

                                      else
                                        text ""
                                    , if inDebt then
                                        span [ Attr.class "w-1.5 h-1.5 rounded-full bg-rose-400 shrink-0" ] []

                                      else
                                        text ""
                                    ]
                                , button
                                    [ Attr.type_ "button"
                                    , onClick actions.onToggleSimMenu
                                    , Attr.title toggleLabel
                                    , Attr.attribute "aria-label" toggleLabel
                                    , Attr.attribute "aria-expanded" (boolAttr simMenuOpen)
                                    , Attr.attribute "data-testid" "sim-menu-toggle"
                                    , Attr.class
                                        ("touch-target inline-flex items-center justify-center w-7 h-7 sm:w-8 sm:h-8 rounded-full cursor-pointer transition-colors shrink-0 "
                                            ++ (if simMenuOpen then
                                                    "bg-brand-yellow text-brand"

                                                else
                                                    "bg-white/10 text-slate-100 hover:bg-white/20"
                                               )
                                        )
                                    ]
                                    [ (if simMenuOpen then
                                        FeatherIcons.x

                                       else
                                        FeatherIcons.menu
                                      )
                                        |> FeatherIcons.withSize 14
                                        |> FeatherIcons.toHtml []
                                    ]
                                ]

                            Sandbox ->
                                [ span [ Attr.class "w-1.5" ] [] ]
                       )
                )
            , case ( mode, simMenuOpen ) of
                ( Sim state, True ) ->
                    simMenuDropdown lang state isGuest simOverlay actions

                _ ->
                    text ""
            ]
        ]


{-| Collapsible Sim controls dropdown anchored under the stats bar hamburger button.
-}
simMenuDropdown : Language -> SimState -> Bool -> SimOverlay -> Actions msg -> Html msg
simMenuDropdown lang state isGuest simOverlay actions =
    let
        clockDisabled =
            isGuest || (state.rules.bankruptcy && state.bankrupt)

        speedButton speed icon =
            let
                active =
                    state.speed == speed

                tip =
                    if isGuest then
                        T.simHostControlsClockLabel lang

                    else
                        T.simSpeedLabel lang speed
            in
            button
                [ Attr.type_ "button"
                , onClick (actions.onSetSimSpeed speed)
                , Attr.disabled clockDisabled
                , Attr.title tip
                , Attr.attribute "aria-label" tip
                , Attr.attribute "aria-pressed" (boolAttr active)
                , Attr.attribute "data-testid" ("sim-speed-" ++ Sim.speedToString speed)
                , Attr.class
                    ("touch-target inline-flex items-center justify-center min-w-8 h-8 px-1.5 rounded-full text-[11px] font-extrabold transition-colors disabled:opacity-40 disabled:cursor-not-allowed "
                        ++ (if active then
                                "bg-brand-yellow text-brand cursor-pointer"

                            else
                                "text-slate-200 hover:bg-white/10 cursor-pointer"
                           )
                    )
                ]
                [ icon ]

        iconOf i =
            i |> FeatherIcons.withSize 13 |> FeatherIcons.toHtml []

        date =
            T.simDateLabel lang (Sim.monthOfYear state) (Sim.year state)

        funds =
            T.nupit lang state.funds

        overlayTip =
            T.simOverlayLabel lang simOverlay

        overlayActive =
            simOverlay /= NoOverlay
    in
    div
        [ Attr.class "absolute top-full mt-2 left-1/2 -translate-x-1/2 w-[min(22rem,calc(100vw-1.5rem))] p-3 rounded-2xl bg-slate-900/95 backdrop-blur-xl border border-brand-yellow/40 shadow-2xl flex flex-col gap-2.5 text-xs"
        , Attr.attribute "data-testid" "sim-hud"
        ]
        [ div [ Attr.class "flex items-center justify-between gap-2 flex-wrap" ]
            [ div [ Attr.class "inline-flex items-center gap-1.5" ]
                [ span
                    [ Attr.class
                        ("inline-flex items-center gap-1 font-mono font-bold tabular-nums "
                            ++ (if state.funds < 0 then
                                    "text-rose-300"

                                else
                                    "text-brand-yellow"
                               )
                        )
                    ]
                    [ iconOf FeatherIcons.disc
                    , text funds
                    ]
                , netBadge lang state
                , if state.rules.bankruptcy && state.monthsInDebt > 0 && not state.bankrupt then
                    span
                        [ Attr.class "px-1.5 py-0.5 rounded-full bg-rose-500/25 border border-rose-400/50 text-[10px] font-mono font-bold text-rose-200"
                        , Attr.attribute "data-testid" "sim-debt-warning"
                        ]
                        [ text (T.simDebtLabel lang state.monthsInDebt Sim.config.bankruptcyMonths) ]

                  else
                    text ""
                ]
            , span
                [ Attr.class "inline-flex items-center gap-1 text-slate-200 font-semibold"
                , Attr.title date
                , Attr.attribute "data-testid" "sim-date"
                ]
                [ iconOf FeatherIcons.calendar
                , text date
                ]
            ]
        , div [ Attr.class "flex items-center justify-between gap-2" ]
            [ demandMeters lang state.demand
            , div [ Attr.class "inline-flex items-center gap-0.5 p-0.5 rounded-full bg-slate-950/70 border border-white/10", Attr.attribute "role" "group", Attr.attribute "aria-label" (T.tr lang "Game speed" "Pelinopeus") ]
                [ speedButton Paused (iconOf FeatherIcons.pause)
                , speedButton Normal (iconOf FeatherIcons.play)
                , speedButton Fast (text "2×")
                , speedButton Fastest (text "4×")
                ]
            ]
        , div [ Attr.class "grid grid-cols-2 gap-1.5 pt-2 border-t border-white/10" ]
            [ button
                [ Attr.type_ "button"
                , onClick actions.onCycleSimOverlay
                , Attr.title overlayTip
                , Attr.attribute "aria-label" overlayTip
                , Attr.attribute "aria-pressed" (boolAttr overlayActive)
                , Attr.attribute "data-testid" "sim-overlay-toggle"
                , Attr.class
                    ("touch-target inline-flex items-center justify-center gap-1.5 h-9 px-2.5 rounded-xl border text-[11px] font-bold cursor-pointer transition-colors "
                        ++ (if overlayActive then
                                "bg-sky-500/25 border-sky-400/50 text-sky-200"

                            else
                                "bg-white/5 border-white/10 text-slate-200 hover:bg-white/10"
                           )
                    )
                ]
                [ iconOf FeatherIcons.layers
                , span [ Attr.class "truncate" ] [ text overlayTip ]
                ]
            , button
                [ Attr.type_ "button"
                , onClick (actions.onToggleModal SimHistoryModal)
                , Attr.title (T.simHistoryHeading lang)
                , Attr.attribute "aria-label" (T.simHistoryHeading lang)
                , Attr.attribute "data-testid" "sim-history-button"
                , Attr.class "touch-target inline-flex items-center justify-center gap-1.5 h-9 px-2.5 rounded-xl bg-white/5 border border-white/10 text-slate-200 hover:bg-white/10 text-[11px] font-bold cursor-pointer transition-colors"
                ]
                [ iconOf FeatherIcons.barChart2
                , span [ Attr.class "truncate" ] [ text (T.simHistoryShortLabel lang) ]
                ]
            ]
        ]


{-| Zone lots of a Sim city with no road access, for the red frames.
-}
noRoadLots : CityGrid -> List LotCoord
noRoadLots city =
    if Sim.isSim city then
        let
            access =
                Zones.roadAccessSet city
        in
        city.lots
            |> Dict.filter (\key el -> Zones.zoneOf el /= Nothing && not (Set.member key access))
            |> Dict.keys
            |> List.map (\( r, c ) -> { row = r, col = c })

    else
        []


{-| Last month's taxes minus upkeep, e.g. "+12".
-}
netBadge : Language -> SimState -> Html msg
netBadge lang state =
    let
        net =
            state.lastIncome - state.lastUpkeep

        tip =
            T.simNetTooltip lang state.lastIncome state.lastUpkeep
    in
    span
        [ Attr.class
            ("font-mono font-bold tabular-nums text-[11px] "
                ++ (if net < 0 then
                        "text-rose-300"

                    else
                        "text-emerald-300"
                   )
            )
        , Attr.title tip
        , Attr.attribute "aria-label" tip
        , Attr.attribute "data-testid" "sim-net"
        ]
        [ text
            ((if net > 0 then
                "+"

              else
                ""
             )
                ++ String.fromInt net
                ++ T.simPerMonthSuffix lang
            )
        ]


{-| Three small bars for residential, commercial and industrial demand,
growing up (green) or down (red) from a middle line.
-}
demandMeters : Language -> City.Types.Demand -> Html msg
demandMeters lang demand =
    let
        bar letter colour value =
            let
                pct =
                    round (abs (clamp -1 1 value) * 50)

                positive =
                    value >= 0
            in
            span [ Attr.class "inline-flex flex-col items-center gap-0.5" ]
                [ span [ Attr.class "relative w-1.5 h-5 rounded-sm bg-white/10 overflow-hidden" ]
                    [ span
                        [ Attr.class "absolute left-0 right-0"
                        , Attr.style "background" colour
                        , Attr.style "height" (String.fromInt pct ++ "%")
                        , Attr.style
                            (if positive then
                                "bottom"

                             else
                                "top"
                            )
                            "50%"
                        , Attr.style "opacity"
                            (if positive then
                                "1"

                             else
                                "0.55"
                            )
                        ]
                        []
                    , span [ Attr.class "absolute left-0 right-0 top-1/2 h-px bg-white/40" ] []
                    ]
                , span [ Attr.class "text-[8px] leading-none font-extrabold text-slate-300" ] [ text letter ]
                ]

        tip =
            T.simDemandTooltip lang demand
    in
    span
        [ Attr.class "inline-flex items-end gap-1"
        , Attr.title tip
        , Attr.attribute "aria-label" tip
        , Attr.attribute "role" "img"
        , Attr.attribute "data-testid" "sim-demand"
        ]
        [ bar (T.zoneLetter lang Residential) Brand.rainbowMediumGreen demand.residential
        , bar (T.zoneLetter lang Commercial) Brand.rainbowBrightLightBlue demand.commercial
        , bar (T.zoneLetter lang Industrial) Brand.legoYellow demand.industrial
        ]


{-| Sim details of a lot in the inspector: residents or jobs, missing road,
upkeep.
-}
simLotDetails : Language -> CityGrid -> LotCoord -> LotElement -> Html msg
simLotDetails lang city coord el =
    case Sim.simState city of
        Just state ->
            let
                key =
                    ( coord.row, coord.col )

                upkeep =
                    Zones.upkeep el
            in
            case Zones.zoneOf el of
                Just zone ->
                    let
                        incomePct =
                            Sim.lotIncomeHundredths city state key el

                        landVal =
                            Zones.landValueOf city key
                    in
                    div [ Attr.class "flex flex-col gap-1", Attr.attribute "data-testid" "lot-sim-details" ]
                        [ p [ Attr.class "text-[11px] font-mono font-bold text-slate-100" ]
                            [ text (T.simOccupantsLabel lang zone (Sim.occupantsOn state key el) (Zones.capacity el)) ]
                        , p [ Attr.class "text-[11px] font-mono text-emerald-300", Attr.attribute "data-testid" "lot-sim-income" ]
                            [ text (T.simLotIncomeLabel lang incomePct) ]
                        , if state.rules.landValue && zone /= Zones.IndustrialZone && abs landVal >= 0.05 then
                            p
                                [ Attr.class
                                    ("text-[11px] font-mono "
                                        ++ (if landVal >= 0 then
                                                "text-emerald-300"

                                            else
                                                "text-rose-300"
                                           )
                                    )
                                , Attr.attribute "data-testid" "lot-land-value"
                                ]
                                [ text (T.simLandValueLabel lang landVal) ]

                          else
                            text ""
                        , if Zones.hasRoadAccess city key then
                            text ""

                          else
                            p
                                [ Attr.class "flex items-center gap-1.5 px-2 py-1 rounded-lg bg-rose-500/20 border border-rose-400/40 text-rose-200 text-[11px] font-bold"
                                , Attr.attribute "data-testid" "lot-no-road"
                                ]
                                [ FeatherIcons.alertTriangle |> FeatherIcons.withSize 12 |> FeatherIcons.toHtml []
                                , span [] [ text (T.simNoRoadNotice lang) ]
                                ]
                        ]

                Nothing ->
                    if upkeep > 0 then
                        p [ Attr.class "text-[11px] font-mono text-slate-300", Attr.attribute "data-testid" "lot-sim-details" ]
                            [ text (T.simUpkeepLabel lang upkeep) ]

                    else
                        text ""

        Nothing ->
            text ""


walkBanner : Language -> Bool -> Bool -> Html msg
walkBanner lang isWalk xboxConnected =
    if isWalk then
        div
            [ Attr.class "absolute top-24 lg:top-16 left-1/2 -translate-x-1/2 z-20 inline-flex items-center gap-[0.4em] px-[1.3em] py-[0.4em] rounded-full bg-slate-900/85 backdrop-blur-md border border-brand-yellow/45 text-brand-yellow hud-notice-text font-bold shadow-lg pointer-events-none whitespace-nowrap max-w-[calc(100%-2rem)] truncate"
            ]
            (if xboxConnected then
                [ XboxHints.badgeScaled BtnLS
                , XboxHints.badgeScaled BtnRS
                , XboxHints.badgeScaled BtnB
                , span [] [ text (T.tr lang "Move · Look · Exit Walk" "Liiku · Katso · Poistu kävelystä") ]
                ]

             else
                [ text (T.walkHint lang) ]
            )

    else
        text ""


toastView : Maybe String -> Html msg
toastView maybeToast =
    case maybeToast of
        Just msg ->
            div
                [ Attr.attribute "role" "status"
                , Attr.attribute "data-testid" "city-toast"
                , Attr.class "absolute top-24 lg:top-16 left-1/2 -translate-x-1/2 z-40 w-max max-w-[calc(100%-2rem)] px-[1.3em] py-[0.4em] rounded-full bg-slate-900/90 backdrop-blur-md border border-brand-yellow/60 text-brand-yellow text-center hud-notice-text font-bold shadow-xl pointer-events-none"
                ]
                [ text msg ]

        Nothing ->
            text ""


bottomActionBar :
    CameraMode
    -> CityGrid
    -> Maybe LotCoord
    -> Bool
    -> Language
    -> Bool
    -> Actions msg
    -> Html msg
bottomActionBar activeMode city selectedLot hasClipboard lang xboxConnected actions =
    let
        modeBtn mode testId icon fullLabel shortLabel =
            let
                active =
                    activeMode == mode
            in
            button
                [ Attr.type_ "button"
                , onClick (actions.onSetCameraMode mode)
                , Attr.attribute "data-testid" testId
                , Attr.attribute "aria-pressed" (boolAttr active)
                , Attr.title fullLabel
                , Attr.attribute "aria-label" fullLabel
                , Attr.class
                    ("touch-target inline-flex items-center gap-1.5 h-8 sm:h-9 px-2.5 sm:px-3 rounded-full text-xs font-bold cursor-pointer transition-all shrink-0 "
                        ++ (if active then
                                "bg-brand-yellow text-brand shadow-sm font-extrabold"

                            else
                                "text-slate-200 hover:bg-white/10"
                           )
                    )
                ]
                [ icon |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml []
                , span [ Attr.class "hidden sm:inline" ] [ text shortLabel ]
                ]

        selectedElement =
            selectedLot
                |> Maybe.andThen (\coord -> Dict.get ( coord.row, coord.col ) city.lots)

        isBuilt =
            selectedElement /= Nothing

        barIconBtn label maybeBtn icon msg testId enabled =
            button
                ([ Attr.type_ "button"
                 , Attr.title label
                 , Attr.attribute "aria-label" label
                 , Attr.attribute "data-testid" testId
                 , Attr.disabled (not enabled)
                 , Attr.class
                    ("touch-target w-9 h-9 inline-flex items-center justify-center rounded-full transition-all shrink-0 "
                        ++ (if enabled then
                                "text-slate-100 hover:bg-white/15 cursor-pointer"

                            else
                                "text-slate-500 opacity-40 cursor-default"
                           )
                    )
                 ]
                    ++ (if enabled then
                            [ onClick msg ]

                        else
                            []
                       )
                )
                [ case maybeBtn of
                    Just btn ->
                        XboxHints.smallHintOrIcon xboxConnected btn (icon |> FeatherIcons.withSize 15 |> FeatherIcons.toHtml [])

                    Nothing ->
                        icon |> FeatherIcons.withSize 15 |> FeatherIcons.toHtml []
                ]
    in
    div [ Attr.class "pointer-events-none fixed bottom-3 left-0 right-0 z-20 flex justify-center px-3" ]
        [ div
            [ Attr.attribute "data-testid" "city-bottom-bar"
            , Attr.class "pointer-events-auto inline-flex items-center gap-1 p-1.5 rounded-full bg-slate-900/80 backdrop-blur-md border border-white/15 shadow-2xl max-w-full overflow-x-auto palette-scroll-x"
            ]
            [ div
                [ Attr.class "inline-flex items-center gap-0.5 p-0.5 rounded-full bg-slate-950/60 border border-white/10 shrink-0"
                , Attr.attribute "role" "group"
                , Attr.attribute "aria-label" (T.tr lang "Camera navigation" "Kameran navigointi")
                ]
                ((if xboxConnected then
                    [ XboxHints.badgeSmall BtnLB ]

                  else
                    []
                 )
                    ++ [ modeBtn OrbitMode "camera-mode-orbit" FeatherIcons.globe (T.modeOrbitLabel lang) (T.modeOrbitLabel lang)
                       , modeBtn WalkMode "toggle-walk-button" FeatherIcons.compass (T.modeWalkLabel lang) (T.modeWalkShort lang)
                       , modeBtn TopDownMode "camera-mode-topdown" FeatherIcons.map (T.modeTopDownLabel lang) (T.modeTopDownShort lang)
                       ]
                    ++ (if xboxConnected then
                            [ XboxHints.badgeSmall BtnRB ]

                        else
                            []
                       )
                )
            , span [ Attr.class "w-px h-5 bg-white/15 mx-0.5 shrink-0" ] []
            , barIconBtn (T.fitViewLabel lang) (Just BtnR3) FeatherIcons.maximize actions.onGlobeReset "camera-fit-button" True
            , barIconBtn (I18n.cameraTakeSnapshot lang) Nothing FeatherIcons.camera actions.onOpenSnapshot "city-render-button" True
            , case selectedLot of
                Just _ ->
                    -- The lot card carries these too; on a phone or tablet both at once
                    -- crowd the map, so the bar repeats them only on a large screen.
                    div [ Attr.class "hidden lg:inline-flex items-center gap-0.5 pl-1 ml-0.5 border-l border-white/15 shrink-0" ]
                        [ barIconBtn (T.actionBuildElement lang isBuilt) (Just BtnA) FeatherIcons.tool actions.onEditSelectedLot "bar-edit-lot-button" True
                        , barIconBtn (T.actionRotateLot lang) (Just BtnY) FeatherIcons.rotateCw actions.onRotateSelectedLot "bar-rotate-lot-button" isBuilt
                        , barIconBtn (T.actionCopyLot lang) Nothing FeatherIcons.copy actions.onCopySelectedLot "bar-copy-lot-button" isBuilt
                        , barIconBtn (T.actionPasteLot lang) Nothing FeatherIcons.clipboard actions.onPasteSelectedLot "bar-paste-lot-button" hasClipboard
                        , barIconBtn (T.deselectLotLabel lang) (Just BtnB) FeatherIcons.x actions.onDeselectLot "bar-close-lot-button" True
                        ]

                Nothing ->
                    span [ Attr.class "hidden md:inline-flex items-center pl-2.5 pr-2 ml-0.5 border-l border-white/15 text-[11px] text-slate-300 font-medium whitespace-nowrap" ]
                        [ text (T.selectLotHint lang) ]
            ]
        ]


lotInspectorCard :
    CityGrid
    -> LotCoord
    -> Bool
    -> Bool
    -> CityRoom
    -> Language
    -> Bool
    -> Int
    -> Actions msg
    -> Html msg
lotInspectorCard city coord hasClipboard showLotTemplates room lang xboxConnected templateCursor actions =
    let
        maybeEl =
            Dict.get ( coord.row, coord.col ) city.lots

        isBuilt =
            maybeEl /= Nothing

        titleText =
            case maybeEl of
                Just el ->
                    el.name

                Nothing ->
                    T.emptyLotTitle lang

        categoryBadge =
            case maybeEl of
                Just el ->
                    let
                        meta =
                            categoryStyle el.category
                    in
                    span [ Attr.class ("inline-flex items-center gap-1 px-2 py-0.5 rounded-full border text-[10px] font-bold shrink-0 " ++ meta.pillClass) ]
                        [ meta.icon |> FeatherIcons.withSize 11 |> FeatherIcons.toHtml []
                        , span [] [ text (T.categoryLabel lang el.category) ]
                        ]

                Nothing ->
                    span [ Attr.class "inline-flex items-center gap-1 px-2 py-0.5 rounded-full border border-white/15 bg-white/5 text-[10px] font-semibold text-slate-300 shrink-0" ]
                        [ FeatherIcons.square |> FeatherIcons.withSize 10 |> FeatherIcons.toHtml []
                        , span [] [ text (T.tr lang "Empty" "Vapaa") ]
                        ]
    in
    div
        [ Attr.attribute "data-testid" "lot-inspector"
        , Attr.class "fixed bottom-20 left-3 right-3 sm:right-auto sm:w-96 lg:bottom-4 lg:left-4 z-20 p-3.5 short:p-2.5 rounded-2xl bg-slate-900/85 backdrop-blur-md border border-white/15 shadow-2xl flex flex-col gap-2.5 short:gap-2"
        ]
        [ div [ Attr.class "flex items-start justify-between gap-2" ]
            [ div [ Attr.class "min-w-0 flex flex-col gap-1" ]
                [ div [ Attr.class "flex flex-wrap items-center gap-1.5" ]
                    [ span [ Attr.class "px-2 py-0.5 rounded-full bg-brand-yellow/15 border border-brand-yellow/35 text-[10px] font-mono font-extrabold text-brand-yellow" ]
                        [ text (T.lotLabel lang coord.col coord.row) ]
                    , categoryBadge
                    ]
                , p [ Attr.class "text-sm font-extrabold text-white truncate" ] [ text titleText ]
                , case maybeEl of
                    Just el ->
                        p [ Attr.class "text-[11px] font-mono text-slate-300" ]
                            [ text (T.heightUnit lang el.heightPlates ++ " • " ++ T.partCountShort lang el.partCount ++ " • " ++ T.brickValueShort lang (Economy.documentCost el.document)) ]

                    Nothing ->
                        p [ Attr.class "text-[11px] text-slate-300 leading-snug short:hidden" ] [ text (T.emptyLotHint lang) ]
                , case maybeEl of
                    Just el ->
                        simLotDetails lang city coord el

                    Nothing ->
                        text ""
                ]
            , button
                [ Attr.type_ "button"
                , onClick actions.onDeselectLot
                , Attr.title (T.tr lang "Close" "Sulje")
                , Attr.attribute "aria-label" (T.tr lang "Close" "Sulje")
                , Attr.class "touch-target w-7 h-7 shrink-0 flex items-center justify-center rounded-full bg-white/10 text-slate-300 cursor-pointer hover:bg-white/20"
                ]
                [ XboxHints.smallHintOrIcon xboxConnected BtnB (FeatherIcons.x |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml []) ]
            ]
        , if room.role /= LocalSolo && room.status /= Connected then
            div
                [ Attr.class "flex items-center gap-1.5 px-2.5 py-1.5 rounded-xl bg-rose-500/20 border border-rose-400/40 text-rose-200 text-[11px] font-bold"
                , Attr.attribute "data-testid" "lot-inspector-offline-warning"
                ]
                [ FeatherIcons.alertTriangle |> FeatherIcons.withSize 13 |> FeatherIcons.toHtml []
                , span [] [ text (T.offlineSaveNotice lang) ]
                ]

          else
            text ""
        , div [ Attr.class "flex items-center gap-1.5" ]
            [ button
                [ Attr.type_ "button"
                , onClick actions.onEditSelectedLot
                , Attr.attribute "data-testid" "edit-lot-3d-button"
                , Attr.class "touch-target flex-1 min-w-0 inline-flex items-center justify-center gap-2 h-10 px-3 rounded-xl bg-brand-yellow text-brand font-extrabold text-xs sm:text-sm cursor-pointer shadow-md active:brightness-110"
                ]
                [ XboxHints.smallHintOrIcon xboxConnected BtnA (FeatherIcons.tool |> FeatherIcons.withSize 15 |> FeatherIcons.toHtml [])
                , span [ Attr.class "truncate" ] [ text (T.actionBuildElement lang isBuilt) ]
                ]
            , button
                [ Attr.type_ "button"
                , onClick actions.onToggleLotTemplates
                , Attr.attribute "data-testid" "toggle-lot-templates"
                , Attr.attribute "aria-expanded" (boolAttr showLotTemplates)
                , Attr.class
                    ("touch-target shrink-0 inline-flex items-center gap-1 h-10 px-2.5 rounded-xl border text-[11px] font-bold cursor-pointer transition-all "
                        ++ (if showLotTemplates then
                                "bg-brand-yellow/20 border-brand-yellow/50 text-brand-yellow"

                            else
                                "bg-white/10 border-white/15 text-slate-200 hover:bg-white/15"
                           )
                    )
                ]
                [ XboxHints.smallHintOrIcon xboxConnected BtnX (FeatherIcons.layers |> FeatherIcons.withSize 13 |> FeatherIcons.toHtml [])
                , span [] [ text (T.lotTemplatesToggle lang) ]
                ]
            ]

        -- A built lot's quick actions. An empty lot has nothing to turn, copy or
        -- clear, so it shows no row of greyed-out buttons: only paste, when
        -- there is something to paste.
        , if isBuilt then
            div [ Attr.class "flex items-center gap-1" ]
                [ quickLotBtn xboxConnected (Just BtnY) (T.actionRotateLot lang) FeatherIcons.rotateCw actions.onRotateSelectedLot "rotate-lot-button" True False
                , quickLotBtn xboxConnected Nothing (T.actionCopyLot lang) FeatherIcons.copy actions.onCopySelectedLot "copy-lot-button" True False
                , quickLotBtn xboxConnected Nothing (T.actionPasteLot lang) FeatherIcons.clipboard actions.onPasteSelectedLot "paste-lot-button" hasClipboard False
                , quickLotBtn xboxConnected Nothing (T.actionClearLot lang) FeatherIcons.trash2 actions.onClearSelectedLot "clear-lot-button" True True
                ]

          else if hasClipboard then
            div [ Attr.class "flex items-center gap-1" ]
                [ quickLotBtn xboxConnected Nothing (T.actionPasteLot lang) FeatherIcons.clipboard actions.onPasteSelectedLot "paste-lot-button" True False ]

          else
            text ""
        , if showLotTemplates then
            div [ Attr.class "pt-1.5 border-t border-white/10 grid grid-cols-3 gap-1.5 max-h-40 overflow-y-auto palette-scroll-y" ]
                (List.indexedMap
                    (\idx tmpl ->
                        templateQuickButton xboxConnected
                            (idx == modBy (max 1 (List.length Templates.all)) templateCursor)
                            lang
                            (if Sim.isSim city then
                                Just (Economy.documentCost tmpl.document)

                             else
                                Nothing
                            )
                            actions.onStampTemplate
                            tmpl
                    )
                    Templates.all
                )

          else
            text ""
        ]


categoryStyle : ElementCategory -> { icon : FeatherIcons.Icon, pillClass : String }
categoryStyle cat =
    case cat of
        Residential ->
            { icon = FeatherIcons.home, pillClass = "bg-sky-500/20 border-sky-400/35 text-sky-200" }

        Commercial ->
            { icon = FeatherIcons.trendingUp, pillClass = "bg-amber-500/20 border-amber-400/35 text-amber-200" }

        Civic ->
            { icon = FeatherIcons.award, pillClass = "bg-purple-500/20 border-purple-400/35 text-purple-200" }

        Park ->
            { icon = FeatherIcons.sun, pillClass = "bg-emerald-500/20 border-emerald-400/35 text-emerald-200" }

        Road ->
            { icon = FeatherIcons.gitBranch, pillClass = "bg-slate-500/25 border-slate-400/35 text-slate-200" }

        Industrial ->
            { icon = FeatherIcons.settings, pillClass = "bg-orange-500/20 border-orange-400/35 text-orange-200" }

        Waterfront ->
            { icon = FeatherIcons.anchor, pillClass = "bg-cyan-500/20 border-cyan-400/35 text-cyan-200" }

        Custom ->
            { icon = FeatherIcons.box, pillClass = "bg-indigo-500/20 border-indigo-400/35 text-indigo-200" }


quickLotBtn : Bool -> Maybe Button -> String -> FeatherIcons.Icon -> msg -> String -> Bool -> Bool -> Html msg
quickLotBtn xboxConnected maybeBtn label icon msg testId enabled danger =
    let
        toneClass =
            if not enabled then
                "bg-white/5 border-white/10 text-slate-500 opacity-40 cursor-default"

            else if danger then
                "bg-white/10 border-white/15 text-rose-300 hover:bg-rose-500/25 hover:border-rose-400/40 cursor-pointer"

            else
                "bg-white/10 border-white/15 text-slate-100 hover:bg-white/20 cursor-pointer"
    in
    button
        ([ Attr.type_ "button"
         , Attr.title label
         , Attr.attribute "aria-label" label
         , Attr.attribute "data-testid" testId
         , Attr.disabled (not enabled)
         , Attr.class ("touch-target w-9 h-9 flex items-center justify-center rounded-xl border transition-all " ++ toneClass)
         ]
            ++ (if enabled then
                    [ onClick msg ]

                else
                    []
               )
        )
        [ case maybeBtn of
            Just btn ->
                XboxHints.smallHintOrIcon xboxConnected btn (icon |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml [])

            Nothing ->
                icon |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml []
        ]


templateQuickButton : Bool -> Bool -> Language -> Maybe Int -> (Template -> msg) -> Template -> Html msg
templateQuickButton xboxConnected focused lang price onStamp tmpl =
    let
        title =
            T.tr lang tmpl.nameEn tmpl.nameFi

        desc =
            T.tr lang tmpl.descriptionEn tmpl.descriptionFi

        tip =
            title
                ++ " ("
                ++ String.fromInt tmpl.heightPlates
                ++ "/32) • "
                ++ desc
                ++ (price |> Maybe.map (\p -> " • " ++ T.nupit lang p) |> Maybe.withDefault "")
    in
    button
        ([ Attr.type_ "button"
         , onClick (onStamp tmpl)
         , Attr.title tip
         , Attr.attribute "aria-label" tip
         , Attr.attribute "data-testid" ("stamp-" ++ tmpl.id)
         , Attr.class "touch-target px-2 py-1.5 rounded-xl bg-slate-800/80 border border-white/10 hover:border-brand-yellow/60 text-left cursor-pointer transition-all active:scale-95"
         ]
            ++ cursorOutlineAttrs (xboxConnected && focused)
            ++ (if xboxConnected && focused then
                    [ BuilderPad.cursorAttribute ]

                else
                    []
               )
        )
        [ p [ Attr.class "text-[11px] font-bold text-slate-100 truncate" ]
            [ text title ]
        , case price of
            Just p ->
                span [ Attr.class "text-[10px] font-mono font-bold text-brand-yellow" ]
                    [ text (T.nupit lang p) ]

            Nothing ->
                span [ Attr.class "text-[10px] font-mono text-sky-300" ]
                    [ text (String.fromInt tmpl.heightPlates ++ "/32") ]
        ]


cameraGlobeCorner : Language -> Camera -> Actions msg -> Html msg
cameraGlobeCorner lang camera actions =
    div [ Attr.class "hidden md:tall:block absolute right-3 bottom-3 z-20" ]
        [ CameraGlobe.view
            { camera = camera
            , onPress = actions.onGlobePress
            , onMove = actions.onGlobeMove
            , onRelease = actions.onGlobeRelease
            , onZoom = actions.onGlobeZoom
            , onZoomDone = actions.onGlobeZoomDone
            , onReset = actions.onGlobeReset
            , extras =
                [ Button.icon
                    { icon = Icon.feather "camera"
                    , label = I18n.cameraTakeSnapshot lang
                    , shortcut = Nothing
                    , pressed = Nothing
                    , enabled = True
                    , showLabel = False
                    }
                    actions.onOpenSnapshot
                ]
            }
        ]


cityMenuOverlay :
    { a
        | city : CityGrid
        , stats : CityStats
        , room : CityRoom
        , roomCodeInput : String
        , language : Language
        , baseUrl : String
        , xboxConnected : Bool
        , modalCursor : Int
        , actions : Actions msg
    }
    -> CityMenuModal
    -> Html msg
cityMenuOverlay cfg activeTab =
    let
        lang =
            cfg.language

        tabButton tab label =
            let
                selected =
                    activeTab == tab
            in
            button
                [ Attr.type_ "button"
                , onClick (cfg.actions.onToggleModal tab)
                , Attr.class
                    ("flex-1 h-9 px-3 rounded-full text-xs font-extrabold cursor-pointer transition-all "
                        ++ (if selected then
                                "bg-brand-yellow text-brand shadow-sm"

                            else
                                "text-slate-300 hover:text-white"
                           )
                    )
                ]
                [ text label ]
    in
    div
        [ Attr.class "fixed inset-0 z-40 flex items-center justify-center bg-black/55 backdrop-blur-sm p-4"
        , onClick (cfg.actions.onToggleModal NoModal)
        ]
        [ div
            [ Attr.class "w-full max-w-md p-5 rounded-3xl bg-slate-900/90 backdrop-blur-xl border border-white/15 shadow-2xl flex flex-col gap-4"
            , Html.Events.stopPropagationOn "click" (Decode.succeed ( cfg.actions.onNoOp, True ))
            ]
            [ div [ Attr.class "flex items-center justify-between gap-2" ]
                [ div [ Attr.class "flex items-center gap-2 min-w-0" ]
                    [ img [ Attr.src "/favicon.svg", Attr.alt "", Attr.class "w-6 h-6 rounded-full shrink-0" ] []
                    , span [ Attr.class "text-sm font-extrabold text-white truncate" ] [ text cfg.city.cityName ]
                    ]
                , button
                    [ Attr.type_ "button"
                    , onClick (cfg.actions.onToggleModal NoModal)
                    , Attr.title (T.tr lang "Close" "Sulje")
                    , Attr.attribute "aria-label" (T.tr lang "Close" "Sulje")
                    , Attr.class "touch-target w-8 h-8 flex items-center justify-center rounded-full bg-white/10 text-slate-300 cursor-pointer hover:bg-white/20 shrink-0"
                    ]
                    [ XboxHints.smallHintOrIcon cfg.xboxConnected BtnB (FeatherIcons.x |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml []) ]
                ]
            , div [ Attr.class "flex items-center gap-1 p-1 rounded-full bg-slate-950/75 border border-white/10" ]
                ((if cfg.xboxConnected then
                    [ XboxHints.badgeSmall BtnLB ]

                  else
                    []
                 )
                    ++ [ tabButton CityFileModal (T.cityFilesTab lang)
                       , tabButton CollabModal (T.roomSharingTab lang)
                       ]
                    ++ (if cfg.xboxConnected then
                            [ XboxHints.badgeSmall BtnRB ]

                        else
                            []
                       )
                )
            , case activeTab of
                CollabModal ->
                    collabPanel cfg.room cfg.roomCodeInput cfg.language cfg.baseUrl cfg.xboxConnected cfg.modalCursor cfg.actions

                _ ->
                    cityFilesPanel cfg.city cfg.stats cfg.language cfg.xboxConnected cfg.modalCursor cfg.actions
            ]
        ]


cityFilesPanel : CityGrid -> CityStats -> Language -> Bool -> Int -> Actions msg -> Html msg
cityFilesPanel city stats lang xboxConnected modalCursor actions =
    let
        focusedIdx =
            modBy 5 modalCursor

        menuBtn idx label icon msg testId =
            button
                ([ Attr.type_ "button"
                 , onClick msg
                 , Attr.attribute "data-testid" testId
                 , Attr.class "touch-target inline-flex items-center gap-2.5 h-11 px-3.5 rounded-2xl bg-slate-800/80 border border-white/15 hover:border-brand-yellow/60 text-xs font-bold text-white cursor-pointer transition-all"
                 ]
                    ++ cursorOutlineAttrs (xboxConnected && idx == focusedIdx)
                )
                [ span [ Attr.class "text-brand-yellow shrink-0" ]
                    [ icon |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [] ]
                , span [] [ text label ]
                ]
    in
    div [ Attr.class "flex flex-col gap-3" ]
        [ div [ Attr.class "flex items-center justify-between gap-2 p-2.5 rounded-2xl bg-slate-950/60 border border-white/10" ]
            [ span [ Attr.class "text-xs font-bold text-slate-300 pl-1" ] [ text (T.gridSizeLabel lang) ]
            , div [ Attr.class "flex items-center gap-1" ]
                (List.map
                    (\size ->
                        let
                            active =
                                city.cols == size

                            locked =
                                case Sim.simState city of
                                    Just state ->
                                        if state.rules.milestones then
                                            size > Sim.maxUnlockedGridSize state || size < city.cols

                                        else
                                            size /= city.cols

                                    Nothing ->
                                        False
                        in
                        button
                            [ Attr.type_ "button"
                            , onClick (actions.onResizeGrid size)
                            , Attr.disabled (locked && not active)
                            , Attr.attribute "data-testid" ("grid-size-" ++ String.fromInt size)
                            , Attr.class
                                ("px-2.5 py-1 rounded-full text-xs font-mono font-bold transition-all disabled:opacity-35 disabled:cursor-not-allowed "
                                    ++ (if active then
                                            "bg-brand-yellow text-brand cursor-pointer"

                                        else
                                            "bg-white/10 text-slate-300 hover:bg-white/20 cursor-pointer"
                                       )
                                )
                            ]
                            [ text (String.fromInt size ++ "×" ++ String.fromInt size) ]
                    )
                    [ 4, 5, 6, 8 ]
                )
            ]
        , div [ Attr.class "grid grid-cols-3 gap-2 text-center p-2.5 rounded-2xl bg-slate-950/45 border border-white/10" ]
            [ miniMetric (T.statRoads lang) (String.fromInt stats.roadConnections)
            , miniMetric (T.statPeak lang) (String.fromInt stats.maxHeightPlates ++ "/32")
            , miniMetric (T.tr lang "Bricks" "Paloja") (String.fromInt stats.totalParts)
            ]
        , div [ Attr.class "grid grid-cols-2 gap-2" ]
            [ menuBtn 0 (T.actionStarterTown lang) FeatherIcons.map actions.onLoadStarterCity "starter-town-button"
            , menuBtn 1 (T.actionNewCity lang) FeatherIcons.filePlus actions.onNewEmptyCity "new-city-button"
            ]
        , div [ Attr.class "flex flex-col gap-2 pt-1 border-t border-white/10" ]
            [ menuBtn 2 (T.actionExportMpd lang) FeatherIcons.box actions.onExportMpd "export-mpd-button"
            , div [ Attr.class "grid grid-cols-2 gap-2" ]
                [ menuBtn 3 (T.actionExportJson lang) FeatherIcons.download actions.onExportJson "export-json-button"
                , menuBtn 4 (T.actionImportJson lang) FeatherIcons.upload actions.onImportJson "import-json-button"
                ]
            ]
        ]


miniMetric : String -> String -> Html msg
miniMetric label value =
    div [ Attr.class "flex flex-col items-center" ]
        [ span [ Attr.class "text-[10px] text-slate-400 font-medium" ] [ text label ]
        , span [ Attr.class "text-xs font-mono font-bold text-white" ] [ text value ]
        ]


viewQrBlock : Language -> String -> Html msg
viewQrBlock lang roomUrl =
    case QrShare.qrCode roomUrl of
        QrShare.QrReady qr ->
            div [ Attr.class "flex justify-center" ]
                [ div
                    [ Attr.style "background" Brand.legoWhite
                    , Attr.style "padding" "8px"
                    , Attr.style "border-radius" "14px"
                    ]
                    [ QRCode.toSvg
                        [ SvgAttr.width "124px"
                        , SvgAttr.height "124px"
                        ]
                        qr
                    ]
                ]

        QrShare.TooLong _ ->
            p
                [ Attr.attribute "data-testid" "room-qrcode-too-long"
                , Attr.class "text-[11px] text-amber-300 text-center"
                ]
                [ text (T.tr lang "Link is too long for a QR code — copy the link instead." "Linkki on liian pitkä QR-koodiksi — kopioi linkki sen sijaan.") ]


collabPanel : CityRoom -> String -> Language -> String -> Bool -> Int -> Actions msg -> Html msg
collabPanel room roomCodeInput lang baseUrl xboxConnected modalCursor actions =
    let
        inRoom =
            room.role /= LocalSolo

        focusedIdx =
            modBy 2 modalCursor

        roomUrl =
            MainMenu.makeCityRoomUrl baseUrl room.roomId
    in
    if inRoom then
        if room.status == Disconnected then
            div [ Attr.class "flex flex-col gap-3.5" ]
                [ div [ Attr.class "flex items-start gap-3 p-3.5 rounded-2xl bg-rose-500/15 border border-rose-500/30" ]
                    [ span [ Attr.class "w-2.5 h-2.5 rounded-full bg-rose-400 mt-1 shrink-0" ] []
                    , div [ Attr.class "flex-1 min-w-0" ]
                        [ p [ Attr.class "text-xs font-black text-rose-200" ] [ text (T.hostOfflineHeading lang) ]
                        , p [ Attr.class "text-[11px] text-rose-300/80 leading-snug mt-1" ] [ text (T.hostOfflineDescription lang) ]
                        ]
                    ]
                , div [ Attr.class "flex items-center justify-between gap-2 p-3 rounded-2xl bg-slate-950/75 border border-white/10" ]
                    [ div []
                        [ span [ Attr.class "text-[11px] text-slate-400" ] [ text (T.tr lang "Room Code" "Huonekoodi") ]
                        , p [ Attr.class "text-lg font-mono font-black text-brand-yellow" ] [ text room.roomId ]
                        ]
                    , button
                        [ Attr.type_ "button"
                        , onClick actions.onCopyRoomLink
                        , Attr.class "touch-target inline-flex items-center gap-1.5 h-9 px-3.5 rounded-full bg-white/10 hover:bg-white/20 text-white text-xs font-extrabold cursor-pointer transition-colors"
                        ]
                        [ FeatherIcons.copy |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml []
                        , span [] [ text (T.copyInviteLink lang) ]
                        ]
                    ]
                , button
                    ([ Attr.type_ "button"
                     , onClick actions.onHostRoom
                     , Attr.attribute "data-testid" "claim-host-button"
                     , Attr.class "touch-target h-11 px-4 rounded-2xl bg-brand-yellow text-brand text-xs font-black cursor-pointer shadow-md hover:brightness-105 transition-all"
                     ]
                        ++ cursorOutlineAttrs (xboxConnected && focusedIdx == 0)
                    )
                    [ text (T.claimHostButton lang) ]
                , button
                    ([ Attr.type_ "button"
                     , onClick actions.onLeaveRoom
                     , Attr.attribute "data-testid" "leave-room-button"
                     , Attr.class "touch-target h-10 px-4 rounded-2xl bg-white/10 hover:bg-white/15 text-slate-300 text-xs font-extrabold cursor-pointer transition-colors"
                     ]
                        ++ cursorOutlineAttrs (xboxConnected && focusedIdx == 1)
                    )
                    [ text (T.leaveRoomButton lang) ]
                ]

        else
            div [ Attr.class "flex flex-col gap-3" ]
                [ div [ Attr.class "flex items-center justify-between gap-2 p-3 rounded-2xl bg-slate-950/75 border border-white/10" ]
                    [ div []
                        [ span [ Attr.class "text-[11px] text-slate-400" ] [ text (T.tr lang "Room Code" "Huonekoodi") ]
                        , p [ Attr.class "text-lg font-mono font-black text-brand-yellow" ] [ text room.roomId ]
                        ]
                    , button
                        ([ Attr.type_ "button"
                         , onClick actions.onCopyRoomLink
                         , Attr.class "touch-target inline-flex items-center gap-1.5 h-9 px-3.5 rounded-full bg-brand-yellow text-brand text-xs font-extrabold cursor-pointer shadow-md"
                         ]
                            ++ cursorOutlineAttrs (xboxConnected && focusedIdx == 0)
                        )
                        [ FeatherIcons.copy |> FeatherIcons.withSize 14 |> FeatherIcons.toHtml []
                        , span [] [ text (T.copyInviteLink lang) ]
                        ]
                    ]
                , Lazy.lazy2 viewQrBlock lang roomUrl
                , div [ Attr.class "flex flex-col gap-1.5" ]
                    [ span [ Attr.class "text-[11px] font-bold uppercase tracking-wider text-slate-400" ]
                        [ text (T.buildersHeading lang) ]
                    , div [ Attr.class "flex flex-wrap gap-1.5" ]
                        (List.map
                            (\peer ->
                                div [ Attr.class "inline-flex items-center gap-1.5 px-2.5 py-1 rounded-full bg-slate-800/90 border border-white/15 text-xs" ]
                                    [ span [ Attr.class "w-2.5 h-2.5 rounded-full", Attr.style "background" peer.color ] []
                                    , span [ Attr.class "font-semibold" ]
                                        [ text
                                            (peer.name
                                                ++ (if peer.slot == room.mySlot then
                                                        " (" ++ T.youTag lang ++ ")"

                                                    else
                                                        ""
                                                   )
                                            )
                                        ]
                                    ]
                            )
                            room.peers
                        )
                    ]
                , button
                    ([ Attr.type_ "button"
                     , onClick actions.onLeaveRoom
                     , Attr.class "touch-target h-10 px-4 rounded-2xl bg-rose-600/85 hover:bg-rose-600 text-white text-xs font-extrabold cursor-pointer"
                     ]
                        ++ cursorOutlineAttrs (xboxConnected && focusedIdx == 1)
                    )
                    [ text (T.leaveRoomButton lang) ]
                ]

    else
        div [ Attr.class "flex flex-col gap-3" ]
            [ p [ Attr.class "text-xs text-slate-300 leading-relaxed" ]
                [ text (T.collabMenuSubtitle lang) ]
            , button
                ([ Attr.type_ "button"
                 , onClick actions.onHostRoom
                 , Attr.attribute "data-testid" "host-room-button"
                 , Attr.class "touch-target h-11 px-4 rounded-2xl bg-brand-yellow text-brand text-sm font-extrabold cursor-pointer shadow-md"
                 ]
                    ++ cursorOutlineAttrs (xboxConnected && focusedIdx == 0)
                )
                [ text (T.hostRoomButton lang) ]
            , div [ Attr.class "flex items-center gap-2 pt-2 border-t border-white/10" ]
                [ input
                    [ Attr.type_ "text"
                    , Attr.value roomCodeInput
                    , onInput actions.onRoomCodeInput
                    , Attr.placeholder (T.joinRoomPlaceholder lang)
                    , Attr.attribute "data-testid" "join-room-input"
                    , Attr.class "flex-1 h-10 px-3 rounded-xl bg-slate-950/80 border border-white/20 text-xs font-mono text-white outline-none focus:border-brand-yellow"
                    ]
                    []
                , button
                    ([ Attr.type_ "button"
                     , onClick actions.onJoinRoom
                     , Attr.attribute "data-testid" "join-room-button"
                     , Attr.class "touch-target h-10 px-4 rounded-xl bg-sky-600 hover:bg-sky-500 text-white text-xs font-extrabold cursor-pointer"
                     ]
                        ++ cursorOutlineAttrs (xboxConnected && focusedIdx == 1)
                    )
                    [ text (T.joinRoomButton lang) ]
                ]
            ]


simHistoryModal : Language -> CityGrid -> SimState -> Bool -> Actions msg -> Html msg
simHistoryModal lang city state xboxConnected actions =
    let
        budgetSeries =
            List.reverse state.history

        popSeries =
            List.reverse state.popHistory

        popNow =
            Sim.population city state

        ruleChip active label =
            span
                [ Attr.class
                    ("px-2 py-0.5 rounded-full text-[10px] font-bold border "
                        ++ (if active then
                                "bg-emerald-500/20 border-emerald-400/50 text-emerald-200"

                            else
                                "bg-white/5 border-white/10 text-slate-500"
                           )
                    )
                ]
                [ text label ]
    in
    div
        [ Attr.class "fixed inset-0 z-40 flex items-center justify-center bg-black/55 backdrop-blur-sm p-4"
        , Attr.attribute "data-testid" "sim-history-modal"
        , onClick (actions.onToggleModal NoModal)
        ]
        [ div
            [ Attr.class "w-full max-w-md p-5 rounded-3xl bg-slate-900/95 backdrop-blur-xl border border-white/15 shadow-2xl flex flex-col gap-3.5"
            , Html.Events.stopPropagationOn "click" (Decode.succeed ( actions.onNoOp, True ))
            ]
            [ div [ Attr.class "flex items-center justify-between gap-2" ]
                [ span [ Attr.class "text-sm font-extrabold text-white" ] [ text (T.simHistoryHeading lang) ]
                , button
                    [ Attr.type_ "button"
                    , onClick (actions.onToggleModal NoModal)
                    , Attr.title (T.tr lang "Close" "Sulje")
                    , Attr.attribute "aria-label" (T.tr lang "Close" "Sulje")
                    , Attr.class "touch-target w-8 h-8 flex items-center justify-center rounded-full bg-white/10 text-slate-300 cursor-pointer hover:bg-white/20"
                    ]
                    [ XboxHints.smallHintOrIcon xboxConnected BtnB (FeatherIcons.x |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml []) ]
                ]
            , viewHistoryChart lang (T.simHistoryBudgetLabel lang) "#f2cd37" budgetSeries
            , viewHistoryChart lang (T.simHistoryPopulationLabel lang) "#38bdf8" popSeries
            , if state.rules.milestones then
                case Sim.nextMilestone state of
                    Just next ->
                        p [ Attr.class "text-[11px] font-mono text-amber-200", Attr.attribute "data-testid" "sim-next-milestone" ]
                            [ text (T.simNextMilestoneLabel lang popNow next.residents next.bonus) ]

                    Nothing ->
                        text ""

              else
                text ""
            , div [ Attr.class "flex flex-col gap-1.5 pt-2 border-t border-white/10" ]
                [ span [ Attr.class "text-[10px] font-bold uppercase tracking-wider text-slate-400" ]
                    [ text (T.simActiveRulesHeading lang) ]
                , div [ Attr.class "flex flex-wrap gap-1.5" ]
                    [ ruleChip state.rules.landValue (T.simRuleLandValueTitle lang)
                    , ruleChip state.rules.bankruptcy (T.simRuleBankruptcyTitle lang)
                    , ruleChip state.rules.milestones (T.simRuleMilestonesTitle lang)
                    , ruleChip state.rules.rezoningFee (T.simRuleRezoningFeeTitle lang)
                    ]
                ]
            ]
        ]


viewHistoryChart : Language -> String -> String -> List Int -> Html msg
viewHistoryChart lang title strokeColor values =
    let
        w =
            320.0

        h =
            72.0

        pad =
            6.0

        latestText =
            case List.reverse values of
                latest :: _ ->
                    String.fromInt latest

                [] ->
                    "—"

        chartBody =
            case values of
                [] ->
                    p [ Attr.class "text-[11px] text-slate-400 py-4 text-center" ]
                        [ text (T.simHistoryEmptyLabel lang) ]

                _ ->
                    let
                        minVal =
                            List.minimum values |> Maybe.withDefault 0 |> toFloat

                        maxVal =
                            List.maximum values |> Maybe.withDefault 1 |> toFloat

                        spanVal =
                            max 1.0 (maxVal - minVal)

                        count =
                            List.length values

                        pointAt i v =
                            let
                                x =
                                    if count <= 1 then
                                        w / 2.0

                                    else
                                        pad + (toFloat i / toFloat (count - 1)) * (w - pad * 2.0)

                                y =
                                    (h - pad) - ((toFloat v - minVal) / spanVal) * (h - pad * 2.0)
                            in
                            String.fromFloat x ++ "," ++ String.fromFloat y

                        pts =
                            values
                                |> List.indexedMap pointAt
                                |> String.join " "
                    in
                    Svg.svg
                        [ SvgAttr.viewBox ("0 0 " ++ String.fromFloat w ++ " " ++ String.fromFloat h)
                        , SvgAttr.class "w-full h-18"
                        , Attr.attribute "role" "img"
                        , Attr.attribute "aria-label" title
                        ]
                        [ Svg.polyline
                            [ SvgAttr.fill "none"
                            , SvgAttr.stroke strokeColor
                            , SvgAttr.strokeWidth "2.5"
                            , SvgAttr.strokeLinejoin "round"
                            , SvgAttr.strokeLinecap "round"
                            , SvgAttr.points pts
                            ]
                            []
                        ]
    in
    div [ Attr.class "p-3 rounded-2xl bg-slate-950/70 border border-white/10 flex flex-col gap-1" ]
        [ div [ Attr.class "flex items-center justify-between text-xs" ]
            [ span [ Attr.class "font-semibold text-slate-300" ] [ text title ]
            , span [ Attr.class "font-mono font-bold text-white" ] [ text latestText ]
            ]
        , chartBody
        ]


simBankruptcyModal : Language -> CityGrid -> SimState -> Bool -> Actions msg -> Html msg
simBankruptcyModal lang city state isGuest actions =
    div
        [ Attr.class "fixed inset-0 z-50 flex items-center justify-center bg-black/70 backdrop-blur-sm p-4"
        , Attr.attribute "data-testid" "sim-bankruptcy-modal"
        ]
        [ div [ Attr.class "w-full max-w-sm p-5 rounded-3xl bg-slate-900 border-2 border-rose-500/70 shadow-2xl flex flex-col gap-3.5 text-center" ]
            [ span [ Attr.class "mx-auto w-11 h-11 rounded-full bg-rose-500/20 text-rose-300 flex items-center justify-center" ]
                [ FeatherIcons.alertTriangle |> FeatherIcons.withSize 22 |> FeatherIcons.toHtml [] ]
            , p [ Attr.class "text-base font-extrabold text-white" ] [ text (T.simBankruptcyHeading lang) ]
            , p [ Attr.class "text-xs text-slate-300 leading-relaxed" ]
                [ text (T.simBankruptcyDescription lang state.monthsInDebt) ]
            , p [ Attr.class "text-[11px] font-mono text-slate-400" ]
                [ text (T.statPopulation lang ++ ": " ++ String.fromInt (Sim.population city state) ++ " • " ++ T.nupit lang state.funds) ]
            , div [ Attr.class "flex flex-col gap-2 pt-1" ]
                [ button
                    [ Attr.type_ "button"
                    , onClick actions.onTakeSimLoan
                    , Attr.disabled isGuest
                    , Attr.attribute "data-testid" "sim-take-loan-button"
                    , Attr.class "touch-target h-11 px-4 rounded-2xl bg-brand-yellow text-brand text-xs font-black cursor-pointer disabled:opacity-40 disabled:cursor-not-allowed"
                    ]
                    [ text (T.simTakeLoanButton lang Sim.config.bailoutLoan) ]
                , button
                    [ Attr.type_ "button"
                    , onClick actions.onOpenMainMenu
                    , Attr.class "touch-target h-10 px-4 rounded-2xl bg-white/10 hover:bg-white/15 text-slate-200 text-xs font-bold cursor-pointer"
                    ]
                    [ text (T.menuButton lang) ]
                ]
            ]
        ]


boolAttr : Bool -> String
boolAttr on =
    if on then
        "true"

    else
        "false"
