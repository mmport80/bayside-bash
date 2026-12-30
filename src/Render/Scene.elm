module Render.Scene exposing (Overlay(..), Ui, cell, ink, musicY, overlay, paper, soundY, startAgainY, stick, view)

{-| Draws one frame on the 192 x 400 canvas: the street, bottles, aliens, him, his
shots, their bullets (always on top and always the brightest thing), effects, the
goo meter and any overlay. Every sprite sits on whole pixels.
-}

import Canvas exposing (Renderable, circle, rect, shapes, texture)
import Canvas.Settings exposing (fill, stroke)
import Canvas.Settings.Advanced exposing (alpha)
import Canvas.Settings.Line exposing (lineWidth)
import Canvas.Texture as Texture exposing (Texture)
import Color exposing (Color)
import Content exposing (AlienKind(..))
import Fx exposing (Fx)
import Render.Font as Font
import Render.Sprites exposing (Sprites)
import Sim.State as State exposing (Alien, GameState, Phase(..), viewH, viewW)
import Sim.Step as Step
import Sim.Vec exposing (Vec)


type Overlay
    = NoOverlay
    | Title (Maybe String)
    | Paused { music : Bool, sounds : Bool }
    | Results (List String)
    | Banner String


type alias Ui =
    { stick : Maybe ( Vec, Vec )
    , stickRadius : Float
    , overlay : Overlay
    , hitboxes : Bool
    , shake : Bool
    , perf : Maybe String
    , note : Maybe String
    }


pink : Color
pink =
    Color.rgb255 0xFF 0x3D 0x8B


white : Color
white =
    Color.rgb255 0xFF 0xFF 0xFF


goo : Color
goo =
    Color.rgb255 0xA6 0xF2 0x3C


gooTail : Color
gooTail =
    Color.rgb255 0x6E 0xA0 0x28


water : Color
water =
    Color.rgb255 0x3F 0xD9 0xFF


ink : Color
ink =
    Color.rgb255 0x14 0x12 0x1C


paper : Color
paper =
    Color.rgb255 0xF4 0xEE 0xDC


px : Float -> Float
px =
    toFloat << round


view : Sprites -> Fx -> Ui -> GameState -> List Renderable
view sprites fx ui s =
    let
        ( sx, sy ) =
            Fx.shakeOffset ui.shake fx

        cam =
            px s.camY

        at p =
            ( px p.x + sx, px p.y - cam + sy )
    in
    List.concat
        [ [ background sprites s cam ( sx, sy ) ]
        , bottles sprites s at
        , train sprites s at
        , saucer sprites s at
        , teacher sprites s at
        , mothership sprites s at
        , rescue sprites s at
        , List.concatMap (alien sprites s at) s.aliens
        , helper sprites s at
        , hero sprites s at
        , toyTrain s at
        , pointers s at
        , shots s at
        , bullets s at
        , effects fx at
        , if ui.hitboxes then
            hitboxes s at

          else
            []
        , hud s
        , bossBar s
        , stick ui
        , overlay sprites ui s
        , perf ui
        ]



-- WORLD


background : Sprites -> GameState -> Float -> ( Float, Float ) -> Renderable
background sprites s cam ( sx, sy ) =
    case Render.Sprites.street s.stageIndex sprites of
        Just tex ->
            texture [] ( sx, sy ) (Texture.sprite { x = 0, y = cam, width = viewW, height = viewH } tex)

        Nothing ->
            shapes [ fill (Color.rgb255 0x5A 0x5E 0x66) ]
                (rect ( 0, 0 ) viewW viewH
                    :: List.map (\b -> rect ( b.x + sx, b.y - cam + sy ) b.w b.h) s.content.stage.solids
                )


cell : Int -> Int -> Int -> Int -> Texture -> Texture
cell w h col row tex =
    Texture.sprite { x = toFloat (col * w), y = toFloat (row * h), width = toFloat w, height = toFloat h } tex


bottles : Sprites -> GameState -> (Vec -> ( Float, Float )) -> List Renderable
bottles sprites s at =
    let
        bob =
            if modBy 60 s.tick < 30 then
                0

            else
                -1

        draw p =
            let
                ( x, y ) =
                    at p
            in
            [ shapes [ fill (Color.rgba 0 0 0 0.3) ] [ rect ( x - 4, y + 5 ) 8 2 ] ]
                ++ (case sprites.aliens of
                        Just tex ->
                            [ texture [] ( x - 12, y - 14 + bob ) (cell 24 24 0 4 tex) ]

                        Nothing ->
                            [ shapes [ fill water ] [ rect ( x - 3, y - 6 + bob ) 6 10 ] ]
                   )

        blink d =
            d.life > s.content.hero.droppedBlink || modBy 10 d.life < 6
    in
    List.concatMap (\( _, p ) -> draw p) (State.placedBottles s)
        ++ List.concatMap (\d -> draw d.pos) (List.filter blink s.dropped)


rescue : Sprites -> GameState -> (Vec -> ( Float, Float )) -> List Renderable
rescue sprites s at =
    let
        drawBubble p =
            let
                ( x, y ) =
                    at p

                wobble =
                    if modBy 40 s.tick < 20 then
                        0

                    else
                        1
            in
            if s.content.stage.rescue.who == "J" then
                case sprites.aliens of
                    Just tex ->
                        [ texture [] ( x - 12, y - 12 + wobble ) (cell 24 24 1 4 tex) ]

                    Nothing ->
                        [ shapes [ stroke goo ] [ circle ( x, y ) 11 ] ]

            else
                shapes [ fill (Color.rgba 0.65 0.95 0.24 0.22) ] [ circle ( x, y + wobble ) 14 ]
                    :: family sprites s.content.stage.rescue.who False ( x, y + wobble + 12 )
                    ++ [ shapes [ stroke goo, lineWidth 1 ] [ circle ( x, y + wobble ) 14 ]
                       , shapes [ fill (Color.rgb255 0xE2 0xFF 0x9C) ] [ rect ( x - 8, y + wobble - 9 ) 2 2 ]
                       ]
    in
    case s.phase of
        Rescue p ->
            drawBubble p

        Freed n ->
            let
                p =
                    { x = s.content.stage.rescue.x, y = s.content.stage.rescue.to }

                ( x, y ) =
                    at p
            in
            if s.content.stage.rescue.who == "J" then
                case sprites.aliens of
                    Just tex ->
                        [ texture [] ( x - 12 + 14, y - 12 - toFloat (modBy 20 n // 10) ) (cell 24 24 2 4 tex) ]

                    Nothing ->
                        []

            else if s.content.stage.teacher /= Nothing || s.content.stage.mothership /= Nothing then
                -- A is off ringing the bell; our parents wait at the door
                []

            else
                family sprites s.content.stage.rescue.who True ( x + 14, y + 10 - toFloat (modBy 20 n // 10) )

        _ ->
            []


{-| Whoever was freed last walks beside him.
-}
helper : Sprites -> GameState -> (Vec -> ( Float, Float )) -> List Renderable
helper sprites s at =
    let
        who =
            State.helper s

        ( x, y ) =
            at { x = s.hero.pos.x - 14, y = s.hero.pos.y }

        step =
            if s.hero.moving && modBy 16 s.tick < 8 then
                1

            else
                0
    in
    if s.knockout > 0 || who == "" then
        []

    else if who == "J" then
        case sprites.aliens of
            Just tex ->
                [ texture [] ( toFloat (round x) - 12, toFloat (round y) - 8 - step ) (cell 24 24 2 4 tex) ]

            Nothing ->
                []

    else
        family sprites who False ( x, y + 12 - step )


{-| J's toy train: an engine and two carriages, running left to right.
-}
toyTrain : GameState -> (Vec -> ( Float, Float )) -> List Renderable
toyTrain s at =
    case s.toyTrain of
        Just p ->
            let
                ( x, y ) =
                    at p

                fx =
                    toFloat (round x)

                fy =
                    toFloat (round y)

                wheels ox =
                    [ rect ( ox + 1, fy + 3 ) 2 2, rect ( ox + 8, fy + 3 ) 2 2 ]
            in
            [ shapes [ fill ink ] [ rect ( fx - 41, fy - 5 ) 42 9 ]
            , shapes [ fill (Color.rgb255 0x3A 0x6E 0xD8) ] [ rect ( fx - 40, fy - 4 ) 11 6 ]
            , shapes [ fill (Color.rgb255 0xF0 0xC0 0x30) ] [ rect ( fx - 27, fy - 4 ) 11 6 ]
            , shapes [ fill (Color.rgb255 0xE0 0x3A 0x2E) ] [ rect ( fx - 14, fy - 4 ) 14 6, rect ( fx - 4, fy - 8 ) 3 4 ]
            , shapes [ fill (Color.rgb255 0xF8 0xF0 0xD8) ] [ rect ( fx - 12, fy - 3 ) 3 2 ]
            , shapes [ fill ink ] (wheels (fx - 40) ++ wheels (fx - 27) ++ wheels (fx - 13))
            ]
                ++ (if modBy 12 s.tick < 6 then
                        [ shapes [ fill (Color.rgba 1 1 1 0.6) ] [ circle ( fx - 3, fy - 11 ) 2 ] ]

                    else
                        []
                   )

        Nothing ->
            []


{-| A points at the mimics near him that haven't woken yet.
-}
pointers : GameState -> (Vec -> ( Float, Float )) -> List Renderable
pointers s at =
    if State.helper s /= "A" then
        []

    else
        s.aliens
            |> List.filter (\a -> a.kind == Mimic && not a.revealed && Step.onScreen s a.pos && Sim.Vec.dist a.pos s.hero.pos < s.content.hero.helpers.pointRange)
            |> List.map
                (\a ->
                    let
                        ( x, y ) =
                            at a.pos

                        bob =
                            toFloat (modBy 2 (s.tick // 12))

                        tx =
                            toFloat (round x)

                        ty =
                            toFloat (round y) - 18 + bob
                    in
                    shapes [ fill (Color.rgb255 0xF8 0xF0 0xD8) ]
                        [ rect ( tx - 3, ty ) 7 2, rect ( tx - 2, ty + 2 ) 5 1, rect ( tx - 1, ty + 3 ) 3 1, rect ( tx, ty + 4 ) 1 1 ]
                )


{-| C or A from the ending sheet, feet at the point.
-}
family : Sprites -> String -> Bool -> ( Float, Float ) -> List Renderable
family sprites who cheer ( x, y ) =
    let
        col =
            (if who == "C" then
                4

             else
                6
            )
                + (if cheer then
                    1

                   else
                    0
                  )
    in
    case sprites.ending of
        Just tex ->
            [ texture [] ( toFloat (round x - 8), toFloat (round y - 24) ) (cell 16 24 col 0 tex) ]

        Nothing ->
            []


alien : Sprites -> GameState -> (Vec -> ( Float, Float )) -> Alien -> List Renderable
alien sprites s at a =
    let
        ( x, y ) =
            at a.pos

        beam =
            s.content.aliens.beamSteps

        rules =
            Content.rulesFor a.kind s.content.aliens

        row =
            case a.kind of
                Drone ->
                    0

                Walker ->
                    1

                Carrier ->
                    2

                Turret ->
                    5

                Trolley ->
                    6

                Mimic ->
                    7

                Pupil ->
                    8

        warning =
            case rules.fire of
                Just f ->
                    not a.harmless && a.fireIn <= f.warn

                Nothing ->
                    False

        col =
            if not a.revealed then
                -- the only clue: a small twitch now and then
                if modBy 150 (a.age + a.id * 37) < 6 then
                    1

                else
                    0

            else if a.flash > 0 then
                3

            else if a.kind == Mimic then
                if warning then
                    4

                else
                    2

            else if warning then
                2

            else
                modBy 2 (a.age // 10)

        body =
            case sprites.aliens of
                Just tex ->
                    texture [] ( x - 12, y - 12 ) (cell 24 24 col row tex)

                Nothing ->
                    shapes [ fill (Color.rgb255 0x9A 0x6A 0xE0) ] [ rect ( x - rules.w / 2, y - rules.h / 2 ) rules.w rules.h ]
    in
    if a.age < beam then
        let
            t =
                toFloat a.age / toFloat beam
        in
        [ shapes [ fill (Color.rgba 0.85 0.8 1 (0.35 * (1 - t))) ] [ rect ( x - 6, 0 ) 12 y ]
        , Canvas.group [ alpha t ] [ body ]
        ]

    else
        [ shapes [ fill (Color.rgba 0 0 0 0.25) ] [ rect ( x - 6, y + 9 ) 12 2 ], body ]
            ++ (if a.kind == Pupil && warning then
                    -- she has called this one's name
                    Font.shadowed (Color.rgb255 0xF8 0xD8 0x78) Font.Center ( x, y - 12 ) "!"

                else
                    []
               )


heroCol : GameState -> Int
heroCol s =
    let
        h =
            s.hero

        dir =
            case h.facing of
                0 ->
                    3

                4 ->
                    2

                5 ->
                    1

                6 ->
                    1

                7 ->
                    1

                _ ->
                    0

        frame =
            if h.moving then
                modBy 2 (h.walk // 8)

            else
                0
    in
    dir * 2 + frame


hero : Sprites -> GameState -> (Vec -> ( Float, Float )) -> List Renderable
hero sprites s at =
    let
        h =
            s.hero

        ( x, y ) =
            at h.pos

        topLeft =
            ( x - 8, y - 12 )

        shadow =
            shapes [ fill (Color.rgba 0 0 0 0.3) ] [ rect ( x - 5, y + 11 ) 10 2 ]

        blinkOff =
            h.safeFor > 0 && modBy 8 h.safeFor < 3 && s.freeze == 0
    in
    case sprites.hero of
        Nothing ->
            [ shadow, shapes [ fill (Color.rgb255 0xE8 0x4A 0x3A) ] [ rect ( x - 5, y - 10 ) 10 20 ] ]

        Just tex ->
            if s.knockout > s.content.hero.knockoutSteps // 2 then
                [ shadow, texture [] topLeft (cell 16 24 0 6 tex) ]

            else if cheering s then
                [ shadow, texture [] topLeft (cell 16 24 1 6 tex) ]

            else if blinkOff then
                [ shadow ]

            else
                let
                    col =
                        heroCol s

                    base =
                        if s.freeze > 0 && modBy 4 s.freeze < 2 then
                            cell 16 24 col 1 tex

                        else
                            cell 16 24 col 0 tex

                    gooLayer =
                        if h.hits > 0 && h.hits < 5 && s.freeze == 0 then
                            [ texture [] topLeft (cell 16 24 col (1 + h.hits) tex) ]

                        else if h.hits > 0 && s.freeze > 0 then
                            [ texture [] topLeft (cell 16 24 col (1 + min 4 h.hits) tex) ]

                        else
                            []
                in
                shadow :: texture [] topLeft base :: gooLayer


cheering : GameState -> Bool
cheering s =
    case s.phase of
        Freed _ ->
            True

        Cleared ->
            True

        _ ->
            False


shots : GameState -> (Vec -> ( Float, Float )) -> List Renderable
shots s at =
    let
        unit sh =
            let
                l =
                    max 0.001 (sqrt (sh.vel.x * sh.vel.x + sh.vel.y * sh.vel.y))
            in
            ( sh.vel.x / l, sh.vel.y / l )

        heads =
            List.map
                (\sh ->
                    let
                        ( x, y ) =
                            at sh.pos
                    in
                    rect ( x - 1, y - 1 ) 2 2
                )
                s.shots

        tails =
            List.concatMap
                (\sh ->
                    let
                        ( x, y ) =
                            at sh.pos

                        ( ux, uy ) =
                            unit sh
                    in
                    [ rect ( px (x - ux * 2) - 1, px (y - uy * 2) - 1 ) 2 2
                    , rect ( px (x - ux * 4) - 1, px (y - uy * 4) - 1 ) 2 2
                    ]
                )
                s.shots
    in
    [ shapes [ fill gooTail ] tails, shapes [ fill goo ] heads ]


bullets : GameState -> (Vec -> ( Float, Float )) -> List Renderable
bullets s at =
    let
        big =
            modBy 12 s.tick < 6

        outer =
            List.concatMap
                (\b ->
                    let
                        ( x, y ) =
                            at b.pos
                    in
                    [ rect ( x - 3, y - 2 ) 6 4, rect ( x - 2, y - 3 ) 4 6 ]
                )
                s.bullets

        rim =
            List.map (\b -> at b.pos |> (\( x, y ) -> rect ( x - 4, y - 2 ) 8 4)) s.bullets
                ++ List.map (\b -> at b.pos |> (\( x, y ) -> rect ( x - 2, y - 4 ) 4 8)) s.bullets

        core =
            List.map
                (\b ->
                    let
                        ( x, y ) =
                            at b.pos
                    in
                    if big then
                        rect ( x - 1, y - 1 ) 2 2

                    else
                        rect ( x - 1, y - 2 ) 2 3
                )
                s.bullets
    in
    [ shapes [ fill (Color.rgba 0.08 0.02 0.08 0.55) ] rim
    , shapes [ fill pink ] outer
    , shapes [ fill white ] core
    ]


effects : Fx -> (Vec -> ( Float, Float )) -> List Renderable
effects fx at =
    List.map
        (\p ->
            let
                ( x, y ) =
                    at p.pos
            in
            shapes [ fill p.colour ] [ rect ( x, y ) p.size p.size ]
        )
        fx.particles
        ++ List.map
            (\r ->
                let
                    ( x, y ) =
                        at r.pos
                in
                shapes [ stroke r.colour, lineWidth 2, alpha (toFloat r.life / 14) ] [ circle ( x, y ) r.radius ]
            )
            fx.rings


hitboxes : GameState -> (Vec -> ( Float, Float )) -> List Renderable
hitboxes s at =
    let
        r =
            s.content.hero

        ( hx, hy ) =
            at s.hero.pos
    in
    [ shapes [ stroke (Color.rgb 1 1 0), lineWidth 1 ]
        (rect ( hx - r.hitbox / 2, hy - r.hitbox / 2 ) r.hitbox r.hitbox
            :: rect ( hx - r.bodyW / 2, hy + r.bodyDy - r.bodyH / 2 ) r.bodyW r.bodyH
            :: List.map (\b -> rect ( b.x, b.y - px s.camY ) b.w b.h) s.content.stage.solids
        )
    ]



-- INTERFACE


hud : GameState -> List Renderable
hud s =
    let
        hits =
            s.hero.hits

        drop i =
            let
                x =
                    4 + toFloat i * 11

                filled =
                    i < hits

                blink =
                    hits == 4 && i == 4 && modBy 30 s.tick < 15
            in
            if filled then
                [ shapes [ fill goo ] [ rect ( x + 2, 3 ) 4 2, rect ( x + 1, 5 ) 6 3, rect ( x, 8 ) 8 4, rect ( x + 1, 12 ) 6 1 ]
                , shapes [ fill white ] [ rect ( x + 2, 8 ) 1 2 ]
                ]

            else
                [ shapes
                    [ fill
                        (if blink then
                            pink

                         else
                            Color.rgba 1 1 1 0.28
                        )
                    ]
                    [ rect ( x + 2, 3 ) 4 2, rect ( x + 1, 5 ) 6 3, rect ( x, 8 ) 8 4, rect ( x + 1, 12 ) 6 1 ]
                ]
    in
    shapes [ fill (Color.rgba 0.05 0.04 0.08 0.55) ] [ rect ( 0, 0 ) viewW 16 ]
        :: List.concatMap drop (List.range 0 4)
        ++ [ shapes [ fill (Color.rgba 1 1 1 0.8) ] [ rect ( 177, 4 ) 3 8, rect ( 183, 4 ) 3 8 ] ]
        ++ Font.shadowed paper Font.Left ( 62, 11 ) (State.gun s).name


stick : Ui -> List Renderable
stick ui =
    case ui.stick of
        Nothing ->
            []

        Just ( o, k ) ->
            [ shapes [ stroke (Color.rgba 1 1 1 0.35), lineWidth 1 ] [ circle ( px o.x, px o.y ) ui.stickRadius ]
            , shapes [ fill (Color.rgba 1 1 1 0.3) ] [ circle ( px k.x, px k.y ) 5 ]
            ]


panel : List String -> List Renderable
panel lines =
    let
        h =
            toFloat (List.length lines * 9 + 10)

        top =
            px ((viewH - h) / 2)
    in
    shapes [ fill (Color.rgba 0.05 0.04 0.1 0.82) ] [ rect ( 12, top ) (viewW - 24) h ]
        :: List.concat (List.indexedMap (\i l -> Font.shadowed paper Font.Center ( viewW / 2, top + 12 + toFloat i * 9 ) l) lines)


overlay : Sprites -> Ui -> GameState -> List Renderable
overlay sprites ui s =
    case ui.overlay of
        NoOverlay ->
            case ( s.knockout > 0, s.freeze > 0, ui.note ) of
                ( True, _, _ ) ->
                    Font.shadowed pink Font.Center ( viewW / 2, 190 ) "KNOCKED OUT!"

                ( _, True, _ ) ->
                    Font.shadowed goo Font.Center ( viewW / 2, 34 ) ((State.gun s).name ++ "!")

                ( _, _, Just n ) ->
                    Font.shadowed paper Font.Center ( viewW / 2, 34 ) n

                _ ->
                    []

        Title saved ->
            title sprites saved

        Paused mix ->
            paused mix

        Results lines ->
            panel lines

        Banner text ->
            panel [ text ]


{-| Where the pause screen's switches and the title's "Start again" sit, for taps.
-}
musicY : Float
musicY =
    196


soundY : Float
soundY =
    226


startAgainY : Float
startAgainY =
    350


paused : { music : Bool, sounds : Bool } -> List Renderable
paused mix =
    let
        onOff b =
            if b then
                "on"

            else
                "off"

        button y label =
            [ shapes [ fill (Color.rgba 1 1 1 0.08) ] [ rect ( 46, y - 11 ) (viewW - 92) 20 ]
            , shapes [ stroke paper, lineWidth 1, alpha 0.5 ] [ rect ( 46.5, y - 10.5 ) (viewW - 93) 19 ]
            ]
                ++ Font.shadowed paper Font.Center ( viewW / 2, y + 3 ) label
    in
    List.concat
        [ [ shapes [ fill (Color.rgba 0.05 0.04 0.1 0.82) ] [ rect ( 24, 140 ) (viewW - 48) 140 ] ]
        , Font.big 2 ink paper Font.Center ( viewW / 2, 166 ) "Paused"
        , button musicY ("Music: " ++ onOff mix.music)
        , button soundY ("Sound: " ++ onOff mix.sounds)
        , Font.shadowed paper Font.Center ( viewW / 2, 264 ) "Tap anywhere else to go on"
        ]


title : Sprites -> Maybe String -> List Renderable
title sprites saved =
    let
        yellow =
            Color.rgb255 0xF8 0xD8 0x78

        lines =
            [ "Aliens have taken the road.", "Get everyone home.", "", "Drag anywhere to walk.", "Your gun fires by itself.", "Getting hit makes it better.", "Water washes the goo off." ]
    in
    List.concat
        [ [ shapes [ fill (Color.rgba 0.05 0.04 0.1 0.6) ] [ rect ( 0, 0 ) viewW viewH ] ]
        , case sprites.ending of
            Just tex ->
                [ texture [] ( 48, 34 ) (Texture.sprite { x = 0, y = 48, width = 96, height = 40 } tex) ]

            Nothing ->
                []
        , Font.big 4 ink yellow Font.Center ( viewW / 2, 118 ) "BAYSIDE"
        , Font.big 4 ink yellow Font.Center ( viewW / 2, 148 ) "BASH"
        , List.concat (List.indexedMap (\i l -> Font.shadowed paper Font.Center ( viewW / 2, 186 + toFloat i * 10 ) l) lines)
        , case saved of
            Just stage ->
                Font.big 2 ink paper Font.Center ( viewW / 2, 290 ) "Tap to go on"
                    ++ Font.shadowed paper Font.Center ( viewW / 2, 306 ) stage
                    ++ [ shapes [ stroke paper, lineWidth 1, alpha 0.5 ] [ rect ( 56.5, startAgainY - 10.5 ) (viewW - 113) 19 ] ]
                    ++ Font.shadowed paper Font.Center ( viewW / 2, startAgainY + 3 ) "Start again"

            Nothing ->
                Font.big 2 ink paper Font.Center ( viewW / 2, 290 ) "Tap to start"
        ]


perf : Ui -> List Renderable
perf ui =
    case ui.perf of
        Just text ->
            [ shapes [ fill (Color.rgba 0 0 0 0.6) ] [ rect ( 0, viewH - 12 ) viewW 12 ] ]
                ++ Font.draw paper Font.Left ( 3, viewH - 3 ) text
                :: []

        Nothing ->
            []



-- THE TRAIN


train : Sprites -> GameState -> (Vec -> ( Float, Float )) -> List Renderable
train sprites s at =
    case ( s.content.stage.boss, s.boss ) of
        ( Just spec, Just b ) ->
            let
                total =
                    toFloat spec.finisherSteps

                ( x0, wobble ) =
                    case s.phase of
                        Freed n ->
                            -- J switched the points: off it rattles into the buffers
                            ( b.x + ((total - toFloat n) / total) ^ 2 * 320, toFloat (modBy 2 (n // 3)) )

                        Cleared ->
                            ( 400, 0 )

                        _ ->
                            ( b.x, 0 )

                ( x, y ) =
                    at { x = x0, y = spec.trackY - 16 + wobble }

                doorsOpen =
                    b.mode == State.Stopped && b.fireIn <= spec.fire.warn

                row =
                    if b.flash > 0 && modBy 2 b.flash == 0 then
                        1

                    else
                        0

                car col dx =
                    case sprites.boss of
                        Just tex ->
                            texture [] ( x + dx, y ) (cell 64 32 col row tex)

                        Nothing ->
                            shapes [ fill (Color.rgb255 0x2E 0x6E 0x4C) ] [ rect ( x + dx, y + 4 ) 64 24 ]

                carriage =
                    if doorsOpen then
                        2

                    else
                        1

                ( _, ty ) =
                    at { x = 0, y = spec.trackY }
            in
            case b.mode of
                State.Warning _ ->
                    if modBy 16 b.timer < 8 then
                        [ shapes [ fill (Color.rgb255 0xFF 0xB0 0x30) ]
                            (List.map (\i -> rect ( 6 + toFloat i * 22, ty - 1 ) 10 2) (List.range 0 8)
                                ++ [ rect ( 1, ty - 12 ) 4 4 ]
                            )
                        , shapes [ fill (Color.rgb255 0xFF 0xF4 0xC8) ] [ rect ( 2, ty - 11 ) 2 2 ]
                        ]

                    else
                        []

                _ ->
                    [ shapes [ fill (Color.rgba 0 0 0 0.3) ] [ rect ( x + 2, y + 28 ) spec.length 2 ]
                    , car carriage 0
                    , car carriage 64
                    , car 0 128
                    ]
                        ++ finisher sprites s spec at

        _ ->
            []


finisher : Sprites -> GameState -> Content.BossSpec -> (Vec -> ( Float, Float )) -> List Renderable
finisher sprites s spec at =
    case s.phase of
        Freed n ->
            let
                ( lx, ly ) =
                    at { x = 20, y = spec.trackY + 34 }

                pulled =
                    n < spec.finisherSteps - 30
            in
            [ shapes [ fill (Color.rgb255 0x4A 0x50 0x60) ] [ rect ( lx - 1, ly + 6 ) 8 3 ]
            , shapes [ fill (Color.rgb255 0xC8 0x3A 0x2A) ]
                [ if pulled then
                    rect ( lx + 5, ly - 2 ) 2 9

                  else
                    rect ( lx, ly - 2 ) 2 9
                ]
            ]
                ++ (case sprites.aliens of
                        Just tex ->
                            [ texture [] ( lx - 2, ly - 12 ) (cell 24 24 2 4 tex) ]

                        Nothing ->
                            []
                   )

        _ ->
            []


saucer : Sprites -> GameState -> (Vec -> ( Float, Float )) -> List Renderable
saucer sprites s at =
    case ( s.content.stage.saucer, s.saucer ) of
        ( Just spec, Just sc ) ->
            let
                total =
                    toFloat spec.finisherSteps

                -- C's trolleys knock it off the roof
                k =
                    case s.phase of
                        Freed n ->
                            (total - toFloat n) / total

                        Cleared ->
                            1

                        _ ->
                            0

                knocked =
                    max 0 (k - 0.55)

                bob =
                    if sc.mode == State.Downed then
                        toFloat (modBy 2 (s.tick // 4))

                    else
                        toFloat (round (sin (toFloat s.tick / 25)))

                ( x, y ) =
                    at { x = spec.x + knocked * 120, y = spec.y - 4 + bob - knocked * knocked * 900 }

                warning =
                    sc.mode == State.Ringing && sc.timer <= spec.ring.warn

                col =
                    if warning then
                        4

                    else
                        3

                row =
                    if sc.flash > 0 && modBy 2 sc.flash == 0 then
                        1

                    else
                        0

                lanes =
                    if sc.mode == State.Lanes && modBy 10 sc.timer < 6 then
                        List.concatMap
                            (\lx ->
                                let
                                    ( px_, py ) =
                                        at { x = lx, y = Step.laneTop spec }
                                in
                                [ shapes [ fill (Color.rgb255 0xF8 0xD8 0x78) ]
                                    [ rect ( px_ - 5, py - 4 ) 10 2, rect ( px_ - 3, py - 2 ) 6 2, rect ( px_ - 1, py ) 2 2 ]
                                ]
                            )
                            sc.lanes

                    else
                        []

                cart i =
                    let
                        ( tx, ty ) =
                            at { x = spec.x - 34, y = Step.laneTop spec + 260 - k * 300 + toFloat i * 11 }
                    in
                    case sprites.aliens of
                        Just tex ->
                            [ texture [] ( tx - 12, ty - 12 ) (cell 24 24 (modBy 2 (s.tick // 4)) 6 tex) ]

                        Nothing ->
                            []

                finisherRow =
                    case s.phase of
                        Freed _ ->
                            List.concatMap cart (List.range 0 5)

                        _ ->
                            []
            in
            (case sprites.boss of
                Just tex ->
                    [ texture [] ( x - 32, y - 16 ) (cell 64 32 col row tex) ]

                Nothing ->
                    [ shapes [ fill (Color.rgb255 0x8A 0x90 0xA4) ] [ rect ( x - spec.w / 2, y - spec.h / 2 ) spec.w spec.h ] ]
            )
                ++ lanes
                ++ finisherRow

        _ ->
            []


teacher : Sprites -> GameState -> (Vec -> ( Float, Float )) -> List Renderable
teacher sprites s at =
    case ( s.content.stage.teacher, s.teacher ) of
        ( Just spec, Just t ) ->
            let
                total =
                    toFloat spec.finisherSteps

                -- A rings the bell: class dismissed, and the pupils carry her off
                k =
                    case s.phase of
                        Freed n ->
                            (total - toFloat n) / total

                        Cleared ->
                            1

                        _ ->
                            0

                lift =
                    max 0 (k - 0.35) ^ 2 * 1400

                gather p =
                    let
                        g =
                            min 1 (k / 0.35)
                    in
                    { x = p.x + (spec.x - p.x) * g * 0.8 + toFloat (modBy 3 (s.tick // 3) - 1)
                    , y = p.y + (spec.y + 10 - p.y) * g * 0.8 - lift
                    }

                ( x, y ) =
                    at { x = spec.x, y = spec.y - lift }

                pose =
                    case t.mode of
                        State.Calling ->
                            1

                        State.Chalk ->
                            2

                        _ ->
                            0

                row =
                    if t.flash > 0 && modBy 2 t.flash == 0 then
                        1

                    else
                        0

                dizzy =
                    t.mode == State.Dismissed && k == 0

                body =
                    case sprites.school of
                        Just tex ->
                            [ texture []
                                ( x
                                    - 24
                                    + (if dizzy then
                                        toFloat (modBy 2 (s.tick // 6))

                                       else
                                        0
                                      )
                                , y - 26
                                )
                                (cell 48 48 pose row tex)
                            ]

                        Nothing ->
                            [ shapes [ fill (Color.rgb255 0x9A 0x5A 0xA8) ] [ rect ( x - spec.w / 2, y - spec.h / 2 ) spec.w spec.h ] ]

                ( bx, by ) =
                    at spec.bell

                ringing =
                    k > 0 && k < 1

                bellFrame =
                    if ringing then
                        modBy 2 (s.tick // 4)

                    else
                        0

                bellSprite =
                    case sprites.school of
                        Just tex ->
                            [ texture [] ( bx - 8, by - 8 ) (Texture.sprite { x = toFloat (bellFrame * 16), y = 96, width = 16, height = 16 } tex) ]

                        Nothing ->
                            []

                stampede =
                    if k > 0 then
                        case sprites.aliens of
                            Just tex ->
                                List.map
                                    (\p ->
                                        let
                                            ( px_, py ) =
                                                at (gather p)
                                        in
                                        texture [] ( px_ - 12, py - 12 ) (cell 24 24 (modBy 2 (s.tick // 5)) 8 tex)
                                    )
                                    spec.pupils

                            Nothing ->
                                []

                    else
                        []

                ringer =
                    if k > 0 then
                        family sprites "A" True ( bx + 14, by + 26 )

                    else
                        []
            in
            bellSprite ++ body ++ stampede ++ ringer

        _ ->
            []


bossBar : GameState -> List Renderable
bossBar s =
    (case ( s.content.stage.teacher, s.teacher ) of
        ( Just spec, Just t ) ->
            if t.mode == State.Dismissed then
                []

            else
                [ shapes [ fill (Color.rgba 0 0 0 0.5) ] [ rect ( 4, 17 ) (viewW - 8) 3 ]
                , shapes [ fill (Color.rgb255 0x9A 0x74 0xE0) ] [ rect ( 4, 17 ) ((viewW - 8) * max 0 t.hp / spec.hp) 3 ]
                ]

        _ ->
            []
    )
        ++ saucerBar s


{-| The mothership, sweeping over the roofs. It glows pink before it fires: a dot
for a fan, a widening circle for a ring. Downed, it shakes and sinks a little.
-}
mothership : Sprites -> GameState -> (Vec -> ( Float, Float )) -> List Renderable
mothership sprites s at =
    case ( s.content.stage.mothership, s.mothership ) of
        ( Just spec, Just m ) ->
            let
                box =
                    Step.motherBox spec m

                downed =
                    m.mode == State.Fleeing

                shake =
                    if downed then
                        toFloat (modBy 3 (s.tick // 2) - 1)

                    else
                        0

                ( x, y ) =
                    at { x = box.x + box.w / 2 + shake, y = box.y + box.h / 2 + toFloat (round (sin (toFloat s.tick / 30))) }

                ( mx, my ) =
                    ( toFloat (round x), toFloat (round (y + box.h / 2 - 2)) )

                fighting =
                    m.mode == State.Fighting

                fanWarn =
                    fighting && m.phase /= 1 && m.fanIn <= spec.fan.warn

                ringWarn =
                    fighting && m.phase /= 0 && m.ringIn <= spec.ring.warn

                warnings =
                    (if fanWarn && modBy 6 m.fanIn < 4 then
                        [ shapes [ fill pink ] [ rect ( mx - 3, my - 1 ) 6 4 ] ]

                     else
                        []
                    )
                        ++ (if ringWarn then
                                [ shapes [ stroke pink, lineWidth 1, alpha 0.7 ]
                                    [ circle ( mx, my ) (8 + toFloat (spec.ring.warn - m.ringIn) * 0.6) ]
                                ]

                            else
                                []
                           )

                flashing =
                    m.flash > 0 && modBy 2 m.flash == 0

                src =
                    if flashing then
                        { x = 0, y = 128 }

                    else
                        { x = toFloat (modBy 2 (s.tick // 20)) * 96, y = 48 }
            in
            case sprites.ending of
                Just tex ->
                    texture []
                        ( toFloat (round x) - 48, toFloat (round y) - 22 )
                        (Texture.sprite { x = src.x, y = src.y, width = 96, height = 40 } tex)
                        :: warnings

                Nothing ->
                    shapes [ fill (Color.rgb255 0x9A 0x74 0xE0) ] [ rect ( x - box.w / 2, y - box.h / 2 ) box.w box.h ] :: warnings

        _ ->
            []


motherBar : GameState -> List Renderable
motherBar s =
    case ( s.content.stage.mothership, s.mothership ) of
        ( Just spec, Just m ) ->
            if m.mode == State.Fleeing then
                []

            else
                [ shapes [ fill (Color.rgba 0 0 0 0.5) ] [ rect ( 4, 17 ) (viewW - 8) 3 ]
                , shapes [ fill (Color.rgb255 0x9A 0x74 0xE0) ] [ rect ( 4, 17 ) ((viewW - 8) * max 0 m.hp / spec.hp) 3 ]
                , shapes [ fill ink ] [ rect ( 4 + (viewW - 8) / 3, 17 ) 1 3, rect ( 4 + (viewW - 8) * 2 / 3, 17 ) 1 3 ]
                ]

        _ ->
            []


saucerBar : GameState -> List Renderable
saucerBar s =
    (case ( s.content.stage.saucer, s.saucer ) of
        ( Just spec, Just sc ) ->
            if sc.mode == State.Downed then
                []

            else
                [ shapes [ fill (Color.rgba 0 0 0 0.5) ] [ rect ( 4, 17 ) (viewW - 8) 3 ]
                , shapes [ fill (Color.rgb255 0x9A 0x74 0xE0) ] [ rect ( 4, 17 ) ((viewW - 8) * max 0 sc.hp / spec.hp) 3 ]
                ]

        _ ->
            []
    )
        ++ trainBar s
        ++ motherBar s


trainBar : GameState -> List Renderable
trainBar s =
    case ( s.content.stage.boss, s.boss ) of
        ( Just spec, Just b ) ->
            if b.mode == State.Stunned then
                []

            else
                [ shapes [ fill (Color.rgba 0 0 0 0.5) ] [ rect ( 4, 17 ) (viewW - 8) 3 ]
                , shapes [ fill (Color.rgb255 0x9A 0x74 0xE0) ] [ rect ( 4, 17 ) ((viewW - 8) * max 0 b.hp / spec.hp) 3 ]
                ]

        _ ->
            []
