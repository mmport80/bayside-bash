module Sim.Stress exposing (new, topUp)

{-| The day-one bullet test: 150 alien bullets, 60 of his shots and 15 aliens on
screen at once, kept topped up every step. He can't be hurt and the aliens can't die.
-}

import Content exposing (AlienKind(..), Content)
import Set
import Sim.Rng as Rng
import Sim.State as State exposing (GameState, viewH, viewW)
import Sim.Vec as Vec


new : Content -> Int -> GameState
new content seed =
    let
        s =
            State.new content seed

        camY =
            1300

        h =
            s.hero

        d =
            s.debug

        aliens =
            List.range 0 14
                |> List.map
                    (\i ->
                        let
                            pos =
                                { x = 20 + toFloat (modBy 5 i) * 38, y = camY + 40 + toFloat (i // 5) * 40 }
                        in
                        { id = 1000 + i
                        , kind =
                            if modBy 3 i == 0 then
                                Walker

                            else
                                Drone
                        , pos = pos
                        , home = pos
                        , hp = 999
                        , fireIn = 60 + i * 7
                        , every = 120
                        , bulletSpeed = Nothing
                        , harmless = False
                        , wave = 999
                        , age = 100
                        , flash = 0
                        , dir = 1
                        , revealed = True
                        , volleys = 0
                        }
                    )
    in
    { s
        | camY = camY
        , lock = Just camY
        , hero = { h | pos = { x = 96, y = camY + 300 }, hits = 4 }
        , fired = Set.fromList (List.range 0 (List.length content.stage.waves))
        , aliens = aliens
        , debug = { d | invincible = True }
    }


topUp : GameState -> GameState
topUp s =
    let
        ( bullets, rng ) =
            fill (150 - List.length s.bullets) s.rng []

        fill n g acc =
            if n <= 0 then
                ( acc, g )

            else
                let
                    ( a, g1 ) =
                        Rng.float g

                    ( b, g2 ) =
                        Rng.float g1

                    ( c, g3 ) =
                        Rng.float g2
                in
                fill (n - 1)
                    g3
                    ({ pos = { x = a * viewW, y = s.camY + 20 + b * 200 }
                     , vel = Vec.fromAngle (40 + c * 100) ((45 + b * 25) / 60)
                     }
                        :: acc
                    )

        ( shots, rng2 ) =
            fillShots (60 - List.length s.shots) rng []

        fillShots n g acc =
            if n <= 0 then
                ( acc, g )

            else
                let
                    ( a, g1 ) =
                        Rng.float g
                in
                fillShots (n - 1)
                    g1
                    ({ pos = { x = a * viewW, y = s.camY + viewH - 20 }
                     , vel = Vec.fromAngle (-90 + (a - 0.5) * 40) 4
                     , damage = 0
                     , pierce = True
                     , homing = True
                     , hit = []
                     , level = 4
                     }
                        :: acc
                    )
    in
    { s
        | bullets = s.bullets ++ bullets
        , shots = s.shots ++ shots
        , rng = rng2
        , aliens = List.map (\a -> { a | hp = 999 }) s.aliens
    }
