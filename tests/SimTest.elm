module SimTest exposing (suite)

import Content exposing (AlienKind(..), Content)
import Dict
import Expect
import Json.Decode as D
import RealContent
import Set
import Sim.State as State exposing (GameEvent(..), GameState, Phase(..))
import Sim.Step as Step exposing (Input)
import Sim.Vec as Vec
import Test exposing (Test, describe, test)


content : Content
content =
    case D.decodeString Content.decoder RealContent.json of
        Ok c ->
            c

        Err e ->
            Debug.todo (D.errorToString e)


fresh : GameState
fresh =
    State.new content 42


{-| A state with the camera parked on an empty stretch, no waves left to come. -}
quiet : GameState
quiet =
    let
        s =
            fresh
    in
    { s | fired = Set.fromList (List.range 0 50), cleared = Set.empty, camY = 2800 }


withHero : (State.Hero -> State.Hero) -> GameState -> GameState
withHero f s =
    { s | hero = f s.hero }


bulletOnHim : GameState -> GameState
bulletOnHim s =
    { s | bullets = [ { pos = s.hero.pos, vel = { x = 0, y = 0 } } ] }


run : Int -> Input -> GameState -> ( GameState, List GameEvent )
run n input s =
    List.foldl (\_ ( st, evs ) -> Step.step input st |> Tuple.mapSecond ((++) evs)) ( s, [] ) (List.range 1 n)


drone : GameState -> Float -> Float -> State.Alien
drone s x y =
    { id = 900
    , kind = Drone
    , pos = { x = x, y = y }
    , home = { x = x, y = y }
    , hp = 50
    , fireIn = 9999
    , every = 9999
    , bulletSpeed = Nothing
    , harmless = True
    , wave = 99
    , age = 100
    , flash = 0
    , dir = 1
    }


suite : Test
suite =
    describe "the rules"
        [ describe "hits"
            [ test "a hit makes the gun better and freezes the game" <|
                \_ ->
                    let
                        ( s, evs ) =
                            Step.step Step.still (bulletOnHim quiet)
                    in
                    Expect.all
                        [ \_ -> Expect.equal 1 s.hero.hits
                        , \_ -> Expect.equal content.hero.freezeSteps s.freeze
                        , \_ -> Expect.equal True (List.member (HeroHit 1 quiet.hero.pos) evs)
                        , \_ -> Expect.equal "Double" (State.gun s).name
                        ]
                        ()
            , test "he can't be hit again while he blinks" <|
                \_ ->
                    let
                        ( s, _ ) =
                            Step.step Step.still (bulletOnHim quiet)

                        ( s2, _ ) =
                            run 30 Step.still (bulletOnHim s)
                    in
                    Expect.equal 1 s2.hero.hits
            , test "a hit pops nearby bullets" <|
                \_ ->
                    let
                        s0 =
                            bulletOnHim quiet

                        near =
                            { pos = Vec.add s0.hero.pos { x = 20, y = -20 }, vel = { x = 0, y = 0 } }

                        far =
                            { pos = Vec.add s0.hero.pos { x = 60, y = -100 }, vel = { x = 0, y = 0 } }

                        ( s, _ ) =
                            Step.step Step.still { s0 | bullets = s0.bullets ++ [ near, far ] }
                    in
                    Expect.equal 1 (List.length s.bullets)
            , test "the fifth hit knocks him out, and he comes back clean at the checkpoint" <|
                \_ ->
                    let
                        ( s, evs ) =
                            Step.step Step.still (bulletOnHim (withHero (\h -> { h | hits = 4 }) quiet))

                        ( back, _ ) =
                            run content.hero.knockoutSteps Step.still s

                        start =
                            List.head content.stage.checkpoints |> Maybe.withDefault { x = 0, y = 0 }
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (List.member (KnockedOut quiet.hero.pos) evs)
                        , \_ -> Expect.equal 0 back.hero.hits
                        , \_ -> Expect.equal start back.hero.pos
                        , \_ -> Expect.equal 0 back.knockout
                        , \_ -> Expect.equal 1 back.stats.knockouts
                        ]
                        ()
            ]
        , describe "bottles"
            [ test "a bottle washes off the goo and resets the gun" <|
                \_ ->
                    let
                        bottle =
                            List.head content.stage.bottles |> Maybe.withDefault { x = 0, y = 0 }

                        s0 =
                            withHero (\h -> { h | hits = 3, pos = bottle }) { quiet | camY = bottle.y - 200 }

                        ( s, evs ) =
                            Step.step Step.still s0
                    in
                    Expect.all
                        [ \_ -> Expect.equal 0 s.hero.hits
                        , \_ -> Expect.equal True (Set.member 0 s.drunk)
                        , \_ -> Expect.equal True (List.member (BottleDrunk bottle) evs)
                        ]
                        ()
            , test "at zero hits the bottle stays where it is" <|
                \_ ->
                    let
                        bottle =
                            List.head content.stage.bottles |> Maybe.withDefault { x = 0, y = 0 }

                        ( s, _ ) =
                            Step.step Step.still (withHero (\h -> { h | pos = bottle }) { quiet | camY = bottle.y - 200 })
                    in
                    Expect.equal False (Set.member 0 s.drunk)
            , test "a dropped bottle vanishes after its time" <|
                \_ ->
                    let
                        ( s, _ ) =
                            run content.hero.droppedLife Step.still { quiet | dropped = [ { pos = { x = 20, y = 2850 }, life = content.hero.droppedLife } ] }
                    in
                    Expect.equal [] s.dropped
            ]
        , describe "shooting"
            [ test "the gun only fires while an alien is on screen" <|
                \_ ->
                    let
                        ( s, _ ) =
                            run 60 Step.still quiet
                    in
                    Expect.equal [] s.shots
            , test "it fires the way he faces" <|
                \_ ->
                    let
                        s0 =
                            withHero (\h -> { h | facing = 0 }) quiet

                        s1 =
                            { s0 | aliens = [ drone s0 (s0.hero.pos.x + 80) s0.hero.pos.y ] }

                        ( s, _ ) =
                            Step.step Step.still s1
                    in
                    Expect.equal True (not (List.isEmpty s.shots) && List.all (\sh -> sh.vel.x > 0 && abs sh.vel.y < 1) s.shots)
            , test "an alien behind him isn't shot at" <|
                \_ ->
                    let
                        s0 =
                            withHero (\h -> { h | facing = 6 }) quiet

                        s1 =
                            { s0 | aliens = [ drone s0 s0.hero.pos.x (s0.hero.pos.y + 60) ] }

                        ( s, _ ) =
                            Step.step Step.still s1
                    in
                    Expect.equal True (List.all (\sh -> sh.vel.y < 0) s.shots)
            , test "each level fires its own number of shots" <|
                \_ ->
                    let
                        shotsAt n =
                            let
                                s0 =
                                    withHero (\h -> { h | hits = n }) quiet
                            in
                            Step.step Step.still { s0 | aliens = [ drone s0 s0.hero.pos.x (s0.hero.pos.y - 100) ] }
                                |> Tuple.first
                                |> .shots
                                |> List.length
                    in
                    Expect.equal [ 1, 2, 3, 3, 5 ] (List.map shotsAt [ 0, 1, 2, 3, 4 ])
            ]
        , describe "moving"
            [ test "a gentle pull back steps him away still facing forwards" <|
                \_ ->
                    let
                        ( s, _ ) =
                            run 30 { x = 0, y = 0.4 } (withHero (\h -> { h | facing = 6 }) quiet)
                    in
                    Expect.all
                        [ \_ -> Expect.equal 6 s.hero.facing
                        , \_ -> Expect.greaterThan quiet.hero.pos.y s.hero.pos.y
                        ]
                        ()
            , test "a full pull turns him round" <|
                \_ ->
                    let
                        ( s, _ ) =
                            run 5 { x = 0, y = 1 } (withHero (\h -> { h | facing = 6 }) quiet)
                    in
                    Expect.equal 2 s.hero.facing
            , test "lifting the thumb stops him at once" <|
                \_ ->
                    let
                        ( moving, _ ) =
                            run 10 { x = 0, y = -1 } quiet

                        ( stopped, _ ) =
                            Step.step Step.still moving
                    in
                    Expect.equal moving.hero.pos stopped.hero.pos
            ]
        , describe "fairness"
            [ test "alien bullets never pass the stage cap" <|
                \_ ->
                    let
                        s0 =
                            { quiet | camY = 1320 }

                        shooters =
                            List.range 0 30
                                |> List.map (\i -> drone s0 (toFloat (6 * i)) 1360)
                                |> List.indexedMap (\i a -> { a | id = i, harmless = False, fireIn = 1, every = 1 })

                        ( s, _ ) =
                            run 5 Step.still (withHero (\h -> { h | pos = { x = 96, y = 1690 } }) { s0 | aliens = shooters })
                    in
                    Expect.atMost content.stage.bulletCap (List.length s.bullets)
            , test "quiet help slows bullets after three knockouts, down to the floor" <|
                \_ ->
                    let
                        at n =
                            Step.slowFactor { quiet | koCounts = Dict.singleton 0 n }
                    in
                    Expect.equal [ 1, 1, 1, 0.9, 0.8, 0.7, 0.7 ] (List.map (at >> (*) 10 >> round >> toFloat >> (\x -> x / 10)) [ 0, 1, 2, 3, 4, 5, 9 ])
            , test "the same inputs give the same game" <|
                \_ ->
                    let
                        inputs =
                            List.range 0 1200 |> List.map (\i -> { x = sin (toFloat i / 40), y = -0.9 })

                        play =
                            List.foldl (\inp s -> Tuple.first (Step.step inp s)) fresh inputs
                    in
                    Expect.equal play play
            ]
        , describe "bots"
            [ test "a bot that drinks whenever it can finishes the stage" <|
                \_ -> Expect.equal True (finishes True)
            , test "a bot that never drinks finishes the stage" <|
                \_ -> Expect.equal True (finishes False)
            ]
        ]


{-| Plays the stage without drawing, for at most 30 minutes of game time. -}
finishes : Bool -> Bool
finishes drinks =
    let
        loop n s =
            if s.phase == Cleared then
                True

            else if n <= 0 then
                False

            else
                loop (n - 1) (Tuple.first (Step.step (bot drinks s) s))
    in
    loop (60 * 60 * 30) fresh


bot : Bool -> GameState -> Input
bot drinks s =
    let
        h =
            s.hero

        threat =
            s.bullets
                |> List.filter (\b -> Vec.dist b.pos h.pos < 40)
                |> List.foldl
                    (\b acc ->
                        let
                            away =
                                Vec.sub h.pos b.pos

                            d =
                                max 4 (Vec.len away)
                        in
                        Vec.add acc (Vec.scale (6 / (d * d)) away)
                    )
                    { x = 0, y = 0 }

        bottle =
            if drinks && h.hits >= 2 then
                (State.placedBottles s |> List.map Tuple.second)
                    ++ List.map .pos s.dropped
                    |> List.filter (\p -> p.y > s.camY && p.y < s.camY + 400)
                    |> List.head

            else
                Nothing

        goal =
            case ( bottle, s.phase ) of
                ( Just p, _ ) ->
                    Vec.sub p h.pos

                ( _, Rescue p ) ->
                    Vec.sub p h.pos

                _ ->
                    case ( s.lock, nearest s, s.content.stage.boss ) of
                        ( Just _, Nothing, Just spec ) ->
                            -- hold the platform below the tracks, facing up
                            if h.pos.y < spec.trackY + 50 then
                                { x = 0, y = 0.3 }

                            else if h.pos.y > spec.trackY + 90 then
                                { x = 0, y = -1 }

                            else
                                { x = 0, y = 0 }

                        ( Just _, Just a, _ ) ->
                            -- face the nearest alien, keeping its distance
                            let
                                to =
                                    Vec.sub a.pos h.pos

                                d =
                                    Vec.len to
                            in
                            if d > 90 then
                                to

                            else if d < 60 then
                                Vec.scale (-0.4 / max 1 d) to

                            else
                                Vec.scale (0.15 / max 1 d) to

                        _ ->
                            { x = lane s - h.pos.x, y = -60 }

        gl =
            Vec.len goal

        v =
            Vec.add (if gl > 1 then Vec.scale (1 / gl) goal else goal) (Vec.scale 3 threat)

        l =
            Vec.len v
    in
    if l < 0.01 then
        Step.still

    else if l > 1 then
        Vec.scale (1 / l) v

    else
        v


{-| The nearest x with nothing solid in the way just ahead. -}
lane : GameState -> Float
lane s =
    let
        h =
            s.hero

        free x =
            not
                (List.any
                    (\b -> not b.low && x + 6 > b.x && x - 6 < b.x + b.w && h.pos.y - 50 < b.y + b.h && h.pos.y + 10 > b.y)
                    s.content.stage.solids
                )
    in
    List.range 2 22
        |> List.map (\i -> toFloat i * 8)
        |> List.filter free
        |> List.sortBy (\x -> abs (x - h.pos.x))
        |> List.head
        |> Maybe.withDefault h.pos.x


nearest : GameState -> Maybe State.Alien
nearest s =
    s.aliens
        |> List.filter (\a -> a.age >= s.content.aliens.beamSteps && Step.onScreen s a.pos && a.kind /= Carrier || (a.kind == Carrier && Step.onScreen s a.pos))
        |> List.sortBy (\a -> Vec.dist a.pos s.hero.pos)
        |> List.head
