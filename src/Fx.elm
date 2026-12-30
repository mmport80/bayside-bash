module Fx exposing (Fx, Particle, Ring, init, react, shakeOffset, tick)

{-| Cosmetic effects: sparks, goo, splashes, rings and screen shake. They live outside
the game state, with their own random numbers, so they never change the rules.
-}

import Color exposing (Color)
import Content exposing (AlienKind(..))
import Sim.Rng as Rng
import Sim.State exposing (GameEvent(..))
import Sim.Vec as Vec exposing (Vec)


type alias Fx =
    { particles : List Particle
    , rings : List Ring
    , shake : Int
    , rng : Int
    }


type alias Particle =
    { pos : Vec, vel : Vec, life : Int, colour : Color, size : Float, gravity : Float }


type alias Ring =
    { pos : Vec, radius : Float, grow : Float, life : Int, colour : Color }


init : Int -> Fx
init seed =
    { particles = [], rings = [], shake = 0, rng = Rng.fromSeed (seed + 7) }


goo : Color
goo =
    Color.rgb255 0xA6 0xF2 0x3C


gooDark : Color
gooDark =
    Color.rgb255 0x5E 0xA8 0x22


water : Color
water =
    Color.rgb255 0x3F 0xD9 0xFF


spark : Color
spark =
    Color.rgb255 0xFF 0xF4 0xC8


grey : Color
grey =
    Color.rgb255 0xB8 0xB8 0xC0


alienPurple : Color
alienPurple =
    Color.rgb255 0x9A 0x6A 0xE0


tick : Fx -> Fx
tick fx =
    { fx
        | particles =
            fx.particles
                |> List.filterMap
                    (\p ->
                        if p.life <= 1 then
                            Nothing

                        else
                            Just { p | pos = Vec.add p.pos p.vel, vel = { x = p.vel.x * 0.94, y = p.vel.y * 0.94 + p.gravity }, life = p.life - 1 }
                    )
        , rings =
            fx.rings
                |> List.filterMap
                    (\r ->
                        if r.life <= 1 then
                            Nothing

                        else
                            Just { r | radius = r.radius + r.grow, life = r.life - 1 }
                    )
        , shake = max 0 (fx.shake - 1)
    }


shakeOffset : Bool -> Fx -> ( Float, Float )
shakeOffset allowed fx =
    if not allowed || fx.shake <= 0 then
        ( 0, 0 )

    else if modBy 2 fx.shake == 0 then
        ( 2, -1 )

    else
        ( -2, 1 )


react : List GameEvent -> Fx -> Fx
react events fx =
    List.foldl one fx events


one : GameEvent -> Fx -> Fx
one ev fx =
    case ev of
        HeroHit _ p ->
            burst 14 [ goo, gooDark ] 2.2 0.05 p { fx | shake = 12, rings = { pos = p, radius = 4, grow = 3, life = 12, colour = goo } :: fx.rings }

        BulletsPopped ps ->
            List.foldl (burst 3 [ goo, gooDark ] 1 0.04) fx ps

        KnockedOut p ->
            burst 24 [ goo, gooDark, spark ] 2.6 0.06 p { fx | shake = 18 }

        BottleDrunk p ->
            burst 16 [ water, spark ] 1.8 0.08 p { fx | rings = { pos = p, radius = 2, grow = 1.5, life = 14, colour = water } :: fx.rings }

        AlienDown kind p ->
            let
                n =
                    if kind == Carrier then
                        20

                    else
                        10
            in
            burst n [ alienPurple, spark, goo ] 1.6 0.02 p fx

        AlienHurt p ->
            burst 2 [ spark ] 0.8 0 p fx

        Clink p ->
            burst 2 [ grey ] 0.6 0 p fx

        BossStunned p ->
            burst 30 [ alienPurple, spark, goo ] 2.4 0.03 p { fx | shake = 16 }

        MimicWoke p ->
            burst 8 [ alienPurple, spark ] 1.2 0 p fx

        SavedByC p ->
            burst 24 [ water, spark, goo ] 2 0.04 p { fx | shake = 10, rings = { pos = p, radius = 4, grow = 2.5, life = 18, colour = water } :: fx.rings }

        Freeing p ->
            burst 30 [ spark, water, goo, alienPurple ] 2 0.03 p fx

        _ ->
            fx


burst : Int -> List Color -> Float -> Float -> Vec -> Fx -> Fx
burst n colours speed gravity p fx =
    List.foldl
        (\i f ->
            let
                ( a, r1 ) =
                    Rng.float f.rng

                ( b, r2 ) =
                    Rng.float r1

                ( c, r3 ) =
                    Rng.float r2

                colour =
                    List.drop (modBy (max 1 (List.length colours)) i) colours |> List.head |> Maybe.withDefault spark
            in
            { f
                | rng = r3
                , particles =
                    { pos = p
                    , vel = Vec.fromAngle (a * 360) (speed * (0.4 + b))
                    , life = 14 + round (c * 16)
                    , colour = colour
                    , size =
                        if c > 0.6 then
                            2

                        else
                            1
                    , gravity = gravity
                    }
                        :: f.particles
            }
        )
        fx
        (List.range 0 (n - 1))
