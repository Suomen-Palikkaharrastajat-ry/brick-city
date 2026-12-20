module LotTypeTest exposing (suite)

{-| Saving a lot from the editor keeps the lot type the player chose
(template or picker) instead of guessing it again from colours and height.
-}

import City.Stats as Stats
import City.Templates as Templates
import City.Types exposing (ElementCategory(..))
import Dict
import Expect
import Main exposing (Flags, Model, Msg(..))
import Pages.Build as Build
import Test exposing (Test, describe, test)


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
    , qualityMode = "auto"
    , qualityTier = "high"
    , devicePixelRatio = 1.0
    , safeMode = False
    }


run : List Msg -> Model -> Model
run msgs model =
    List.foldl (\msg m -> Tuple.first (Main.update msg m)) model msgs


{-| Open the selected lot in the editor, apply `msgs` there, and save.
Returns the saved lot's category.
-}
saveSelectedLotWith : List Build.Msg -> Maybe ElementCategory
saveSelectedLotWith msgs =
    let
        m0 =
            Tuple.first (Main.init baseFlags)

        saved =
            run (EditSelectedLot :: List.map BuildMsg (msgs ++ [ Build.Finish ])) m0
    in
    m0.selectedLot
        |> Maybe.andThen (\c -> Dict.get ( c.row, c.col ) saved.city.lots)
        |> Maybe.map .category


suite : Test
suite =
    describe "Lot type on save"
        [ test "a template's type is kept" <|
            \_ ->
                saveSelectedLotWith [ Build.ApplyTemplate Templates.industrialPlant ]
                    |> Expect.equal (Just Industrial)
        , test "the picker overrides the template's type" <|
            \_ ->
                saveSelectedLotWith
                    [ Build.ApplyTemplate Templates.microHouse
                    , Build.CategoryChanged Commercial
                    ]
                    |> Expect.equal (Just Commercial)
        , test "\"Detect\" guesses the type from the build" <|
            \_ ->
                saveSelectedLotWith
                    [ Build.ApplyTemplate Templates.centralPark
                    , Build.CategoryChanged Custom
                    ]
                    |> Expect.equal
                        (Just
                            (Stats.inferCategory Templates.centralPark.document
                                Templates.centralPark.heightPlates
                            )
                        )
        ]
