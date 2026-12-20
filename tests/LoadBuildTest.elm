module LoadBuildTest exposing (suite)

{-| Unit tests for Brick City's shared build loading integration (`City.Ingest`,
`City.QrShare`, and `Pages.Build`).
-}

import City.Ingest as Ingest
import City.QrShare as QrShare
import City.Templates as Templates
import City.Types exposing (ElementCategory(..), LotCoord, ViewMode(..))
import Expect
import Game.QrShare as SharedQr
import Html.Attributes as Attr
import I18n exposing (Language(..))
import LDraw.Document as Document
import Main
import Pages.Build as Build exposing (BuilderTab(..), Msg(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


baseConfig :
    { ldrawBase : String
    , ldrawFallbackBase : String
    , supportsPointerEvents : Bool
    , language : Language
    , width : Int
    , height : Int
    }
baseConfig =
    { ldrawBase = "/raw"
    , ldrawFallbackBase = "/raw"
    , supportsPointerEvents = True
    , language = En
    , width = 1280
    , height = 800
    }


sampleLdr : String
sampleLdr =
    """0 Name: Mini Tower
1 71 0 0 0 1 0 0 0 1 0 0 0 1 41539.dat
1 4 0 -24 0 1 0 0 0 1 0 0 0 1 3005.dat
"""


initBuild : Build.Model
initBuild =
    Build.init baseConfig
        (LotCoord 0 0)
        { name = "Empty Lot"
        , category = Custom
        , templateId = Nothing
        , document = Document.parse Templates.centralPark.ldrawText
        }
        |> Tuple.first


testId : String -> Selector.Selector
testId id =
    Selector.attribute (Attr.attribute "data-testid" id)


suite : Test
suite =
    describe "Brick City shared build loading"
        [ describe "City.Ingest.decodeElementInput"
            [ test "decodes #b/... link round-trip" <|
                \_ ->
                    let
                        doc =
                            Document.parse sampleLdr

                        link =
                            Ingest.encodeElementLink doc
                    in
                    Ingest.decodeElementInput Nothing link
                        |> Result.map (\d -> List.length (Document.flattenedPlacements d.document))
                        |> Expect.equal (Ok 2)
            , test "decodes full URL with #model=... and extra params" <|
                \_ ->
                    let
                        url =
                            "https://kaupunki.palikkaharrastajat.fi/#model=1%2071%200%200%200%201%200%200%200%201%200%200%200%201%2041539.dat&lang=fi"
                    in
                    Ingest.decodeElementInput Nothing url
                        |> Result.map (\d -> List.length (Document.flattenedPlacements d.document))
                        |> Expect.equal (Ok 1)
            , test "decodes raw LDraw text" <|
                \_ ->
                    Ingest.decodeElementInput Nothing sampleLdr
                        |> Result.map (\d -> ( d.title, List.length (Document.flattenedPlacements d.document) ))
                        |> Expect.equal (Ok ( "Mini Tower", 2 ))
            , test "rejects empty input" <|
                \_ ->
                    Ingest.decodeElementInput Nothing "   "
                        |> Expect.err
            ]
        , describe "City.QrShare.parseScanned"
            [ test "accepts city #b/... URL" <|
                \_ ->
                    QrShare.parseScanned "https://kaupunki.palikkaharrastajat.fi/#b/abc123"
                        |> Expect.equal (Ok "#b/abc123")
            , test "accepts bare #model=... fragment" <|
                \_ ->
                    QrShare.parseScanned "#model=1%204%200%200%200%201%200%200%200%201%200%200%200%201%203005.dat"
                        |> Expect.equal (Ok "#model=1%204%200%200%200%201%200%200%200%201%200%200%200%201%203005.dat")
            , test "rejects pienajot. host" <|
                \_ ->
                    QrShare.parseScanned "https://pienajot.palikkaharrastajat.fi/#b/abc123"
                        |> Expect.equal (Err (SharedQr.OtherGameLink "racer"))
            , test "rejects ohoi. host" <|
                \_ ->
                    QrShare.parseScanned "https://ohoi.palikkaharrastajat.fi/#b/abc123"
                        |> Expect.equal (Err (SharedQr.OtherGameLink "sails"))
            , test "rejects rakenna. host" <|
                \_ ->
                    QrShare.parseScanned "https://rakenna.palikkaharrastajat.fi/#b/abc123"
                        |> Expect.equal (Err SharedQr.PlayLink)
            , test "rejects /game/ links" <|
                \_ ->
                    QrShare.parseScanned "https://kaupunki.palikkaharrastajat.fi/#/game/room1"
                        |> Expect.equal (Err SharedQr.PlayLink)
            , test "rejects room= links" <|
                \_ ->
                    QrShare.parseScanned "https://kaupunki.palikkaharrastajat.fi/#room=ABC"
                        |> Expect.equal (Err SharedQr.RoomLink)
            ]
        , describe "Pages.Build import modal and messages"
            [ test "ImportBuildTab renders shared loadBuildDialog controls" <|
                \_ ->
                    let
                        ( opened, _, _ ) =
                            Build.update (SelectTab ImportBuildTab) initBuild
                    in
                    Build.view opened
                        |> Query.fromHtml
                        |> Expect.all
                            [ Query.has [ testId "load-build-dialog" ]
                            , Query.has [ testId "paste-input" ]
                            , Query.has [ testId "paste-submit" ]
                            , Query.has [ testId "paste-clipboard" ]
                            , Query.has [ testId "scan-qr" ]
                            , Query.has [ testId "upload-ldraw" ]
                            , Query.has [ testId "copy-build-link" ]
                            ]
            , test "ClipboardPasted loads valid LDraw text into the lot" <|
                \_ ->
                    let
                        ( updated, _, _ ) =
                            Build.update (ClipboardPasted sampleLdr) initBuild
                    in
                    Build.document updated
                        |> Document.flattenedPlacements
                        |> List.length
                        |> Expect.equal 2
            , test "ClipboardFailed displays an error message in the import modal" <|
                \_ ->
                    let
                        ( opened, _, _ ) =
                            Build.update (SelectTab ImportBuildTab) initBuild

                        ( failed, _, _ ) =
                            Build.update (ClipboardFailed "denied") opened
                    in
                    Build.view failed
                        |> Query.fromHtml
                        |> Query.has [ testId "paste-error" ]
            , test "ScannedCode loads valid #b/... link and rejects foreign game link" <|
                \_ ->
                    let
                        link =
                            "https://kaupunki.palikkaharrastajat.fi/"
                                ++ Ingest.encodeElementLink (Document.parse sampleLdr)

                        ( loaded, _, _ ) =
                            Build.update (ScannedCode link) initBuild

                        ( opened, _, _ ) =
                            Build.update (SelectTab ImportBuildTab) initBuild

                        ( rejected, _, _ ) =
                            Build.update (ScannedCode "https://pienajot.palikkaharrastajat.fi/#b/abc") opened
                    in
                    Expect.all
                        [ \_ ->
                            Build.document loaded
                                |> Document.flattenedPlacements
                                |> List.length
                                |> Expect.equal 2
                        , \_ ->
                            Build.view rejected
                                |> Query.fromHtml
                                |> Query.has [ testId "paste-error" ]
                        ]
                        ()
            ]
        , describe "Club workbench routes and carried import"
            [ test "isBuildRouteHash detects #build and #build&b/ hashes" <|
                \_ ->
                    Expect.equal [ True, True, False, False ]
                        (List.map Main.isBuildRouteHash
                            [ "#build"
                            , "#build&b/abc123"
                            , "#city"
                            , "#b/abc123"
                            ]
                        )
            , test "Main.init opens LotEditorPage directly on #build" <|
                \_ ->
                    let
                        ( model, _ ) =
                            Main.init
                                { savedAudioMuted = False
                                , savedCityJson = ""
                                , savedCitySavedAt = 0
                                , initialRoomId = ""
                                , ldrawBase = "/raw"
                                , ldrawFallbackBase = "/raw"
                                , initialHash = "#build"
                                , predecodedInitialBytes = Nothing
                                , language = "fi"
                                , supportsPointerEvents = True
                                , baseUrl = "https://kaupunki.palikkaharrastajat.fi/"
                                , coarsePointer = False
                                , qualityMode = "auto"
                                , qualityTier = "high"
                                , devicePixelRatio = 1
                                , safeMode = False
                                }
                    in
                    Expect.equal ( LotEditorPage, True ) ( model.viewMode, model.builder /= Nothing )
            , test "Main.init loads a valid #b/... element into clipboard on CityPage" <|
                \_ ->
                    let
                        link =
                            Ingest.encodeElementLink (Document.parse sampleLdr)

                        ( model, _ ) =
                            Main.init
                                { savedAudioMuted = False
                                , savedCityJson = ""
                                , savedCitySavedAt = 0
                                , initialRoomId = ""
                                , ldrawBase = "/raw"
                                , ldrawFallbackBase = "/raw"
                                , initialHash = link
                                , predecodedInitialBytes = Nothing
                                , language = "fi"
                                , supportsPointerEvents = True
                                , baseUrl = "https://kaupunki.palikkaharrastajat.fi/"
                                , coarsePointer = False
                                , qualityMode = "auto"
                                , qualityTier = "high"
                                , devicePixelRatio = 1
                                , safeMode = False
                                }
                    in
                    Expect.equal ( CityPage, Just 2 )
                        ( model.viewMode, Maybe.map .partCount model.clipboard )
            ]
        ]
