port module Ports exposing (audio, vibrate)

{-| The only doors between Elm and JavaScript. JS plays sound and buzzes; it never decides.
-}

import Json.Encode as E


port vibrate : Int -> Cmd msg


{-| A list of commands for js/audio.js, built by Sound.
-}
port audio : E.Value -> Cmd msg
