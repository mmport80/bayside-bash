module Render.Ending exposing (view)

{-| Draws the ending: the house with the mothership, the room with the cake, then
the credits over the road home in daylight.
-}

import Canvas exposing (Renderable, rect, shapes, texture)
import Canvas.Settings exposing (fill)
import Canvas.Settings.Advanced exposing (GlobalCompositeOperationMode(..), compositeOperationMode)
import Canvas.Texture as Texture exposing (Texture)
import Color
import Content exposing (Content, Point)
import Ending exposing (Ending, Phase(..))
import Render.Font as Font
import Render.Scene as Scene exposing (cell)
import Render.Sprites exposing (Sprites)
import Sim.State exposing (viewH, viewW)


view : Content -> Sprites -> Ending -> List Renderable
view content sprites e =
    case e.phase of
        Outside ->
            outside content sprites e

        Inside ->
            inside content sprites e

        _ ->
            credits content sprites e


backdrop : Maybe Texture -> List Renderable
backdrop tex =
    case tex of
        Just t ->
            [ texture [] ( 0, 0 ) t ]

        Nothing ->
            [ shapes [ fill (Color.rgb255 0x16 0x14 0x32) ] [ rect ( 0, 0 ) viewW viewH ] ]


sheet : Sprites -> Float -> Float -> { x : Float, y : Float, w : Float, h : Float } -> List Renderable
sheet sprites x y r =
    case sprites.ending of
        Just tex ->
            [ texture [] ( toFloat (round x), toFloat (round y) ) (Texture.sprite { x = r.x, y = r.y, width = r.w, height = r.h } tex) ]

        Nothing ->
            []


{-| Someone standing with their feet at p.
-}
person : Sprites -> String -> Bool -> Point -> List Renderable
person sprites who cheer p =
    let
        col =
            (case who of
                "dad" ->
                    0

                "mum" ->
                    2

                "C" ->
                    4

                _ ->
                    6
            )
                + (if cheer then
                    1

                   else
                    0
                  )
    in
    if who == "J" then
        case sprites.aliens of
            Just tex ->
                [ texture [] ( toFloat (round p.x - 12), toFloat (round p.y - 24 + 3) ) (cell 24 24 2 4 tex) ]

            Nothing ->
                []

    else
        sheet sprites (p.x - 8) (p.y - 24) { x = toFloat col * 16, y = 0, w = 16, h = 24 }


{-| Him, with as much goo as he finished with.
-}
hero : Sprites -> Ending -> Point -> List Renderable
hero sprites e p =
    case sprites.hero of
        Just tex ->
            let
                col =
                    e.facing
                        * 2
                        + (if e.moving then
                            modBy 2 (e.walk // 8)

                           else
                            0
                          )

                at =
                    ( toFloat (round p.x - 8), toFloat (round p.y - 24) )
            in
            texture [] at (cell 16 24 col 0 tex)
                :: (if e.hits > 0 then
                        [ texture [] at (cell 16 24 col (e.hits + 1) tex) ]

                    else
                        []
                   )

        Nothing ->
            []


byFeet : List ( Float, List Renderable ) -> List Renderable
byFeet =
    List.sortBy Tuple.first >> List.concatMap Tuple.second



-- OUTSIDE


outside : Content -> Sprites -> Ending -> List Renderable
outside content sprites e =
    let
        o =
            content.ending.outside

        t =
            toFloat e.t

        door =
            o.door

        out =
            clamp 0 1 ((t - toFloat o.stepOut) / toFloat o.stepSteps)

        shouting =
            e.t >= o.shoutAt && e.t < o.shoutAt + o.shoutFor

        place ( who, p ) =
            let
                q =
                    { x = door.x + (p.x - door.x) * out, y = door.y - 8 + (p.y - door.y + 8) * out }

                hop =
                    if shouting && modBy 16 (e.t + round p.x) < 8 then
                        2

                    else
                        0
            in
            ( q.y, person sprites who shouting { q | y = q.y - hop } )

        wob =
            if e.t >= o.wobbleAt then
                sin (t * 0.5) * min 6 ((t - toFloat o.wobbleAt) / 10)

            else
                0

        lift =
            if e.t >= o.leaveAt then
                ((t - toFloat o.leaveAt) ^ 2) / 40

            else
                0

        ship =
            sheet sprites
                (o.mothership.x + wob + lift * 0.6)
                (o.mothership.y + 2 * sin (t / 30) - lift)
                { x = toFloat (modBy 2 (e.t // 20)) * 96, y = 48, w = 96, h = 40 }

        family =
            if e.t >= o.stepOut then
                List.map place o.family

            else
                []
    in
    List.concat
        [ backdrop sprites.home
        , if e.t >= o.doorOpens then
            sheet sprites (door.x - 8) (door.y - 40) { x = 96, y = 24, w = 16, h = 28 }

          else
            []
        , ship
        , byFeet (( e.hero.y, hero sprites e e.hero ) :: family)
        , if shouting then
            bubble "GET OFF OUR ROAD!" (door.y - 64) (modBy 6 e.t < 3)

          else
            []
        ]


bubble : String -> Float -> Bool -> List Renderable
bubble text y jiggle =
    let
        w =
            toFloat (Font.width text + 12)

        dx =
            if jiggle then
                1

            else
                0
    in
    [ shapes [ fill Scene.ink ] [ rect ( (viewW - w) / 2 - 1 + dx, y - 1 ) (w + 2) 15 ]
    , shapes [ fill Scene.paper ] [ rect ( (viewW - w) / 2 + dx, y ) w 13 ]
    , shapes [ fill Scene.paper ] [ rect ( viewW / 2 - 2 + dx, y + 13 ) 5 3 ]
    , Font.draw Scene.ink Font.Center ( viewW / 2 + dx, y + 9 ) text
    ]



-- INSIDE


inside : Content -> Sprites -> Ending -> List Renderable
inside content sprites e =
    let
        i =
            content.ending.inside

        out =
            e.t >= i.outAt

        lookup who =
            List.filter (\( k, _ ) -> k == who) i.family |> List.head |> Maybe.map Tuple.second

        behind =
            List.filter (\( k, p ) -> k /= "hero" && p.y < i.table.y + 20) i.family

        front =
            List.filter (\( k, p ) -> k /= "hero" && p.y >= i.table.y + 20) i.family

        cheer =
            out && modBy 30 e.t < 20

        him =
            case lookup "hero" of
                Just p ->
                    hero sprites { e | facing = 0, moving = False } p

                Nothing ->
                    []

        cakeFrame =
            if out then
                2

            else
                modBy 2 (e.t // 10)

        puff =
            if e.t >= i.blowAt && e.t < i.outAt then
                case lookup "hero" of
                    Just p ->
                        let
                            k =
                                toFloat (e.t - i.blowAt) / toFloat (i.outAt - i.blowAt)
                        in
                        List.map
                            (\n ->
                                let
                                    f =
                                        clamp 0 1 (k * 1.4 - toFloat n * 0.15)
                                in
                                shapes [ fill (Color.rgba 1 1 1 (0.8 - f * 0.6)) ]
                                    [ rect ( toFloat (round (p.x + 4 + (i.cake.x - p.x - 4) * f)), toFloat (round (p.y - 18 + toFloat n - 4 * f)) ) 2 1 ]
                            )
                            (List.range 0 3)

                    Nothing ->
                        []

            else
                []
    in
    List.concat
        [ backdrop sprites.room
        , List.concatMap (\( k, p ) -> person sprites k cheer p) behind
        , him
        , sheet sprites i.table.x i.table.y { x = 0, y = 88, w = 120, h = 40 }
        , sheet sprites (i.cake.x - 16) (i.cake.y - 22) { x = toFloat cakeFrame * 32, y = 24, w = 32, h = 24 }
        , puff
        , List.concatMap (\( k, p ) -> person sprites k cheer p) front
        , if out then
            Font.shadowed (Color.rgb255 0xF8 0xD8 0x78) Font.Center ( viewW / 2, 56 ) "HAPPY BIRTHDAY!"

          else
            []
        ]



-- CREDITS


credits : Content -> Sprites -> Ending -> List Renderable
credits content sprites e =
    let
        cam =
            toFloat (round e.camY)

        street =
            case Render.Sprites.street 0 sprites of
                Just tex ->
                    [ texture [] ( 0, 0 ) (Texture.sprite { x = 0, y = cam, width = viewW, height = viewH } tex) ]

                Nothing ->
                    []

        line ( y, text ) =
            if y - cam > -10 && y - cam < viewH + 10 then
                Font.shadowed Scene.paper Font.Center ( viewW / 2, y - cam ) text

            else
                []
    in
    List.concat
        [ street
        , [ shapes [ compositeOperationMode Screen, fill (Color.rgb255 0x50 0x48 0x30) ] [ rect ( 0, 0 ) viewW viewH ] ]
        , List.concatMap line content.ending.credits.lines
        ]
