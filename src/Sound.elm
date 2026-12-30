module Sound exposing (ending, fromEvents, mix, music, song, unlocked)

{-| Turns game events into commands for js/audio.js. The music has one layer per hit,
so it is told the gun level whenever that changes.
-}

import Content exposing (AlienKind(..))
import Ending
import Json.Encode as E
import Ports
import Sim.State exposing (GameEvent(..))


fromEvents : List GameEvent -> Cmd msg
fromEvents events =
    let
        cues =
            List.concatMap cue events
                |> dedupe []
    in
    if List.isEmpty cues then
        Cmd.none

    else
        Ports.audio (E.list identity cues)


music : Int -> Cmd msg
music level =
    Ports.audio (E.list identity [ musicCue level ])


ending : List Ending.Cue -> Cmd msg
ending cues =
    if List.isEmpty cues then
        Cmd.none

    else
        Ports.audio
            (E.list
                (\c ->
                    case c of
                        Ending.Sfx name ->
                            sfx name 0

                        Ending.Music level ->
                            musicCue level
                )
                cues
            )


{-| Which tune plays: one per stage, then 4 for a boss fight.
-}
song : Int -> Cmd msg
song n =
    Ports.audio (E.list identity [ E.object [ ( "kind", E.string "song" ), ( "n", E.int n ) ] ])


{-| Music and sound effects on or off.
-}
mix : Bool -> Bool -> Cmd msg
mix musicOn soundsOn =
    Ports.audio (E.list identity [ E.object [ ( "kind", E.string "mix" ), ( "music", E.bool musicOn ), ( "sfx", E.bool soundsOn ) ] ])


unlocked : Cmd msg
unlocked =
    Ports.audio (E.list identity [ E.object [ ( "kind", E.string "start" ) ] ])


musicCue : Int -> E.Value
musicCue level =
    E.object [ ( "kind", E.string "music" ), ( "level", E.int level ) ]


sfx : String -> Int -> E.Value
sfx name level =
    E.object [ ( "kind", E.string "sfx" ), ( "name", E.string name ), ( "level", E.int level ) ]


cue : GameEvent -> List E.Value
cue ev =
    case ev of
        Fired level ->
            [ sfx "shot" level ]

        HeroHit hits _ ->
            [ sfx "hit" hits, musicCue hits ]

        KnockedOut _ ->
            [ sfx "knockout" 0, musicCue -1 ]

        Respawned ->
            [ musicCue 0 ]

        BottleDrunk _ ->
            [ sfx "drink" 0, musicCue 0 ]

        AlienDown kind _ ->
            [ sfx
                (if kind == Carrier then
                    "bigpop"

                 else
                    "pop"
                )
                0
            ]

        AlienHurt _ ->
            [ sfx "tick" 0 ]

        Clink _ ->
            [ sfx "clink" 0 ]

        AlienShot _ ->
            [ sfx "enemy" 0 ]

        BottleDropped _ ->
            [ sfx "drop" 0 ]

        Beamed _ ->
            [ sfx "beam" 0 ]

        Freeing _ ->
            [ sfx "rescue" 0, musicCue -1 ]

        StageCleared ->
            [ sfx "clear" 0 ]

        BulletsPopped _ ->
            []

        TrainHorn ->
            [ sfx "horn" 0 ]

        BossStunned _ ->
            [ sfx "stunned" 0, musicCue -1 ]

        MimicWoke _ ->
            [ sfx "surprise" 0 ]

        Whistle ->
            [ sfx "whistle" 0 ]

        SavedByC _ ->
            [ sfx "save" 0, musicCue 4 ]


{-| One of each cue per frame is plenty.
-}
dedupe : List String -> List E.Value -> List E.Value
dedupe seen cues =
    case cues of
        [] ->
            []

        c :: rest ->
            let
                key =
                    E.encode 0 c
            in
            if List.member key seen then
                dedupe seen rest

            else
                c :: dedupe (key :: seen) rest
