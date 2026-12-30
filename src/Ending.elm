module Ending exposing (Cue(..), Ending, Phase(..), init, skip, step)

{-| The ending, as a pure scene like the stage: outside our parents' house the family
shouts the mothership away, he walks to the door himself, blows out the candles
inside, and the credits roll back down the road he came along.
-}

import Content exposing (Content, Point)
import Sim.State exposing (viewH, viewW)
import Sim.Step exposing (Input)
import Sim.Vec as Vec exposing (Vec)


type Phase
    = Outside
    | Inside
    | Credits
    | Over


type alias Ending =
    { phase : Phase
    , t : Int
    , hero : Vec
    , facing : Int
    , walk : Int
    , moving : Bool
    , idle : Int
    , hits : Int
    , camY : Float
    }


type Cue
    = Sfx String
    | Music Int


init : Content -> Int -> ( Ending, List Cue )
init content hits =
    ( { phase = Outside
      , t = 0
      , hero = content.ending.outside.start
      , facing = 1
      , walk = 0
      , moving = False
      , idle = 0
      , hits = hits
      , camY = 0
      }
    , [ Music -1, Sfx "ufo" ]
    )


{-| A tap during the credits goes straight to the results.
-}
skip : Ending -> Ending
skip e =
    if e.phase == Credits then
        { e | phase = Over }

    else
        e


step : Content -> Input -> Ending -> ( Ending, List Cue )
step content input e0 =
    let
        e =
            { e0 | t = e0.t + 1 }

        o =
            content.ending.outside

        i =
            content.ending.inside

        at n cue =
            if e.t == n then
                [ cue ]

            else
                []
    in
    case e.phase of
        Outside ->
            if e.t < o.walkAt then
                ( e
                , List.concat
                    [ at o.doorOpens (Sfx "door")
                    , at o.shoutAt (Sfx "shout")
                    , at o.leaveAt (Sfx "leave")
                    , at (o.walkAt - 1) (Music 1)
                    ]
                )

            else
                let
                    e2 =
                        walk content input e
                in
                if Vec.dist e2.hero o.door < o.doorRadius then
                    ( { e2 | phase = Inside, t = 0 }, [ Sfx "door", Music -1 ] )

                else
                    ( e2, [] )

        Inside ->
            if e.t >= i.creditsAt then
                ( { e | phase = Credits, t = 0, camY = toFloat (round content.stage.length) - viewH }, [ Music 4 ] )

            else
                ( e, at i.blowAt (Sfx "blow") ++ at i.outAt (Sfx "birthday") )

        Credits ->
            if e.camY > 0 then
                ( { e | camY = max 0 (e.camY - content.ending.credits.speed), t = 0 }, [] )

            else if e.t >= content.ending.credits.hold then
                ( { e | phase = Over }, [] )

            else
                ( e, [] )

        Over ->
            ( e0, [] )


{-| He walks up the garden himself. If the stick is left alone for a while, he
heads for the door on his own, so nobody gets stuck at the gate.
-}
walk : Content -> Input -> Ending -> Ending
walk content input e =
    let
        o =
            content.ending.outside

        l =
            Vec.len input

        idle =
            if l > content.hero.deadzone then
                0

            else
                e.idle + 1

        dir =
            if l > content.hero.deadzone then
                input

            else if idle > o.autoAfter then
                toward e.hero o

            else
                { x = 0, y = 0 }

        dl =
            Vec.len dir

        v =
            if dl > 0 then
                Vec.scale (content.hero.speed / 60 / dl * min 1 (max dl l)) dir

            else
                dir

        next =
            Vec.add e.hero v

        ( gx0, gx1 ) =
            o.gate

        ( wy0, wy1 ) =
            o.wall

        blocked p =
            p.y < o.minY || p.y > o.maxY || p.x < o.edge || p.x > viewW - o.edge || (p.y > wy0 && p.y < wy1 && (p.x < gx0 || p.x > gx1))

        moved =
            if not (blocked next) then
                next

            else if not (blocked { next | y = e.hero.y }) then
                { next | y = e.hero.y }

            else if not (blocked { next | x = e.hero.x }) then
                { next | x = e.hero.x }

            else
                e.hero

        moving =
            dl > 0 && moved /= e.hero
    in
    { e
        | hero = moved
        , idle = idle
        , moving = moving
        , walk =
            if moving then
                e.walk + 1

            else
                0
        , facing =
            if dl > 0 then
                facingOf dir

            else
                e.facing
    }


{-| Up the footpath to the gate, then up the garden path to the door.
-}
toward : Vec -> Content.Outside -> Vec
toward p o =
    let
        ( gx0, gx1 ) =
            o.gate

        mid =
            (gx0 + gx1) / 2

        target =
            if p.y > Tuple.first o.wall && abs (p.x - mid) > 4 then
                { x = mid, y = p.y }

            else
                o.door
    in
    Vec.sub target p


{-| 0 down, 1 up, 2 left, 3 right: the hero sheet's column pairs.
-}
facingOf : Point -> Int
facingOf d =
    if abs d.x > abs d.y then
        if d.x < 0 then
            2

        else
            3

    else if d.y < 0 then
        1

    else
        0
