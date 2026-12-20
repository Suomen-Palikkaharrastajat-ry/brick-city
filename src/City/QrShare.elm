module City.QrShare exposing
    ( defaultShareBase
    , parseScanned
    , qrCode
    , shareUrl
    )

{-| QR sharing and scan validation for Brick City elements (`Game.QrShare`).
-}

import Game.QrShare as SharedQr exposing (QrCode, ScanConfig, ScanRejection)


{-| Public origin used when building share links without a browser base URL.
-}
defaultShareBase : String
defaultShareBase =
    "https://kaupunki.palikkaharrastajat.fi/"


scanConfig : ScanConfig
scanConfig =
    { otherGameHosts =
        [ ( "pienajot.", "racer" )
        , ( "ohoi.", "sails" )
        ]
    }


{-| Build a shareable URL for a `#b/...` element hash.
-}
shareUrl : String -> String -> String
shareUrl =
    SharedQr.shareUrl defaultShareBase


{-| Encode a shareable URL as a QR code up to `Game.QrShare.maxQrLength`.
-}
qrCode : String -> QrCode
qrCode =
    SharedQr.qrCode


{-| Validate a scanned QR payload for Brick City's lot editor.
-}
parseScanned : String -> Result ScanRejection String
parseScanned =
    SharedQr.parseScanned scanConfig
