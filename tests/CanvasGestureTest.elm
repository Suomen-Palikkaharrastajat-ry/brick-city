module CanvasGestureTest exposing (suite)

{-| Touch gestures on the city canvas (`Main`, `CanvasPointer*` messages):

  - one finger orbits, as a mouse drag does;
  - two fingers pinch: spreading them zooms in, closing them zooms out, moving
    both pans, and the azimuth stays put (no orbit jitter from two fingers
    steering one drag);
  - lifting the fingers after a pinch is never a tap, and the finger left over
    keeps orbiting;
  - a cancelled pointer ends its drag;
  - on a touch screen the city opens with no lot selected.

-}

import Expect
import Main exposing (Flags, Model, Msg(..))
import Math.Vector3 as Vec3
import Test exposing (Test, describe, test)
import UI.CameraGlobe as CameraGlobe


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
    , coarsePointer = True
    , qualityMode = "auto"
    , qualityTier = "high"
    , devicePixelRatio = 2.0
    , safeMode = False
    }


initMain : Model
initMain =
    Tuple.first (Main.init baseFlags)


run : List Msg -> Model -> Model
run msgs model =
    List.foldl (\msg m -> Tuple.first (Main.update msg m)) model msgs


{-| Two fingers down at x = 200 ± `half` (y = 300), then moved to ± `half2`.
-}
pinch : Float -> Float -> List Msg
pinch half half2 =
    [ CanvasPointerDown 1 (200 - half) 300 0 False
    , CanvasPointerDown 2 (200 + half) 300 0 False
    , CanvasPointerMove 1 (200 - half2) 300
    , CanvasPointerMove 2 (200 + half2) 300
    ]


suite : Test
suite =
    describe "City canvas touch gestures"
        [ test "one finger dragging orbits the camera" <|
            \_ ->
                let
                    after =
                        run [ CanvasPointerDown 1 100 300 0 False, CanvasPointerMove 1 180 300 ] initMain
                in
                abs (after.camera.azimuth - initMain.camera.azimuth)
                    |> Expect.greaterThan 1.0e-6
        , test "spreading two fingers zooms in" <|
            \_ ->
                (run (pinch 40 120) initMain).camera.distance
                    |> Expect.lessThan initMain.camera.distance
        , test "closing two fingers zooms out" <|
            \_ ->
                (run (pinch 120 40) initMain).camera.distance
                    |> Expect.greaterThan initMain.camera.distance
        , test "a pinch does not orbit" <|
            \_ ->
                (run (pinch 40 120) initMain).camera.azimuth
                    |> Expect.within (Expect.Absolute 1.0e-9) initMain.camera.azimuth
        , test "moving both fingers together pans" <|
            \_ ->
                let
                    after =
                        run
                            [ CanvasPointerDown 1 160 300 0 False
                            , CanvasPointerDown 2 240 300 0 False
                            , CanvasPointerMove 1 160 380
                            , CanvasPointerMove 2 240 380
                            ]
                            initMain
                in
                Vec3.distance initMain.camera.target after.camera.target
                    |> Expect.greaterThan 0
        , test "lifting both fingers after a pinch selects no lot" <|
            \_ ->
                run (pinch 40 120 ++ [ CanvasPointerUp 1 80 300, CanvasPointerUp 2 320 300 ]) initMain
                    |> .selectedLot
                    |> Expect.equal initMain.selectedLot
        , test "the finger left after a pinch keeps orbiting" <|
            \_ ->
                let
                    lifted =
                        run (pinch 40 120 ++ [ CanvasPointerUp 2 320 300 ]) initMain

                    moved =
                        run [ CanvasPointerMove 1 160 300 ] lifted
                in
                abs (moved.camera.azimuth - lifted.camera.azimuth)
                    |> Expect.greaterThan 1.0e-6
        , test "a cancelled pointer ends its drag" <|
            \_ ->
                let
                    cancelled =
                        run [ CanvasPointerDown 1 100 300 0 False, CanvasPointerCancel 1 ] initMain
                in
                (run [ CanvasPointerMove 1 180 300 ] cancelled).camera.azimuth
                    |> Expect.within (Expect.Absolute 1.0e-9) cancelled.camera.azimuth
        , test "on a touch screen the city opens with no lot card over the map" <|
            \_ -> Expect.equal Nothing initMain.selectedLot
        , test "with a mouse the city opens with a lot selected, as before" <|
            \_ ->
                (Tuple.first (Main.init { baseFlags | coarsePointer = False })).selectedLot
                    |> Expect.notEqual Nothing
        , test "the context menu (no pointer) leaves a drag going" <|
            \_ ->
                let
                    dragging =
                        run [ CanvasPointerDown 1 100 300 2 False, CanvasPointerCancel -1 ] initMain
                in
                Expect.notEqual dragging.camera.target (run [ CanvasPointerMove 1 180 340 ] dragging).camera.target
        , test "GlobeZoom smoothly maps slider levels across the camera zoom range" <|
            \_ ->
                let
                    atZero =
                        run [ GlobeZoom 0.0 ] initMain

                    atQuarter =
                        run [ GlobeZoom 0.25 ] initMain

                    atHalf =
                        run [ GlobeZoom 0.5 ] initMain

                    atThreeQuarter =
                        run [ GlobeZoom 0.75 ] initMain

                    atOne =
                        run [ GlobeZoom 1.0 ] initMain
                in
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 1.0e-3) 0.0 (CameraGlobe.zoomLevel atZero.camera)
                    , \_ -> Expect.within (Expect.Absolute 1.0e-3) 0.25 (CameraGlobe.zoomLevel atQuarter.camera)
                    , \_ -> Expect.within (Expect.Absolute 1.0e-3) 0.5 (CameraGlobe.zoomLevel atHalf.camera)
                    , \_ -> Expect.within (Expect.Absolute 1.0e-3) 0.75 (CameraGlobe.zoomLevel atThreeQuarter.camera)
                    , \_ -> Expect.within (Expect.Absolute 1.0e-3) 1.0 (CameraGlobe.zoomLevel atOne.camera)
                    , \_ -> Expect.greaterThan atHalf.camera.distance atQuarter.camera.distance
                    , \_ -> Expect.greaterThan atThreeQuarter.camera.distance atHalf.camera.distance
                    ]
                    ()
        ]
