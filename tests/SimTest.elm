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


{-| A state with the camera parked on an empty stretch, no waves left to come.
-}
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
    , revealed = True
    , volleys = 0
    }


suite : Test
suite =
    describe "the rules"
        [ describe "helpers"
            [ test "C saves him from one knockout in stage 3, leaving him on 4 hits" <|
                \_ ->
                    let
                        inStage3 =
                            { quiet | stageIndex = 2 } |> withHero (\h -> { h | hits = 4 })

                        ( s, evs ) =
                            Step.step Step.still (bulletOnHim inStage3)

                        ( s2, _ ) =
                            Step.step Step.still (bulletOnHim (withHero (\h -> { h | safeFor = 0 }) { s | freeze = 0 }))
                    in
                    Expect.all
                        [ \_ -> Expect.equal 4 s.hero.hits
                        , \_ -> Expect.equal 0 s.knockout
                        , \_ -> Expect.equal True (List.member (SavedByC quiet.hero.pos) evs)
                        , \_ -> Expect.equal True (s2.knockout > 0)
                        ]
                        ()
            , test "J's toy train sweeps up the bullets in its way" <|
                \_ ->
                    let
                        p =
                            quiet.hero.pos

                        far =
                            { pos = { x = 150, y = p.y - 34 }, vel = { x = 0, y = 0 } }

                        start =
                            { quiet | stageIndex = 1, trainIn = 0, bullets = [ far ] }

                        ( s, evs ) =
                            run 90 Step.still start
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (List.member Whistle evs)
                        , \_ -> Expect.equal [] s.bullets
                        ]
                        ()
            ]
        , describe "hits"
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
        , test "nothing that walks or rolls is put down inside a wall" <|
            \_ ->
                content.stages
                    |> List.concatMap groundSpawns
                    |> Expect.equalLists []
        , test "every attack is fair: bullets at 45 to 70 px a second, warned 0.4 s ahead" <|
            \_ ->
                unfair
                    |> Expect.equalLists []
        , describe "bots"
            [ test "a bot that drinks whenever it can finishes every stage" <|
                \_ -> Expect.equal (List.length content.stages) (finishes True)
            , test "a bot that never drinks finishes every stage" <|
                \_ -> Expect.equal (List.length content.stages) (finishes False)
            ]
        ]


{-| Plays every stage without drawing, for at most 30 minutes of game time, and
says how many it finished.
-}
finishes : Bool -> Int
finishes drinks =
    let
        loop n s =
            if s.phase == Cleared then
                case State.nextStage s of
                    Just next ->
                        loop n next

                    Nothing ->
                        s.stageIndex + 1

            else if n <= 0 then
                s.stageIndex

            else
                loop (n - 1) (Tuple.first (Step.step (bot drinks s) s))
    in
    loop (60 * 60 * 45) fresh


bot : Bool -> GameState -> Input
bot drinks s =
    let
        h =
            s.hero

        trolleys =
            s.aliens
                |> List.filter (\a -> a.kind == Trolley)
                |> List.map (\a -> { pos = a.pos, vel = { x = 0, y = 0 } })

        threat =
            (s.bullets ++ trolleys)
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
                    if p.y < h.pos.y - 10 && lane s /= h.pos.x then
                        { x = lane s - h.pos.x, y = -60 }

                    else
                        Vec.sub p h.pos

                ( _, Rescue p ) ->
                    Vec.sub p h.pos

                _ ->
                    case ( s.lock, nearest s, s.content.stage.boss ) of
                        ( Just _, Nothing, Nothing ) ->
                            -- the saucer: stand between its trolley lanes, below the roof;
                            -- the teacher: stand in the gap between her pupils
                            if s.mothership /= Nothing then
                                -- hold the middle below it, facing up; aim help reaches its sweep
                                if h.pos.y > 330 then
                                    { x = (96 - h.pos.x) / 20, y = -1 }

                                else if h.pos.y < 280 then
                                    { x = 0, y = 0.4 }

                                else
                                    { x = clamp -0.04 0.04 ((96 - h.pos.x) / 40), y = -0.15 }

                            else if s.teacher /= Nothing then
                                -- nudge up and step back, so he keeps facing her
                                if h.pos.y > 490 then
                                    { x = (96 - h.pos.x) / 20, y = -1 }

                                else if h.pos.y < 440 then
                                    { x = 0, y = 0.4 }

                                else
                                    { x = clamp -0.04 0.04 ((96 - h.pos.x) / 40), y = -0.15 }

                            else if s.saucer == Nothing then
                                { x = 0, y = 0 }

                            else
                                let
                                    x =
                                        if h.pos.x < 96 then
                                            68

                                        else
                                            124
                                in
                                { x = (x - h.pos.x) / 20, y = (300 - h.pos.y) / 20 }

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
                            if not (clearShot s h.pos a.pos) then
                                -- something solid in the way: step out from behind it
                                { x =
                                    -- go round towards the middle, where the gaps are
                                    if abs (96 - h.pos.x) > 12 then
                                        96 - h.pos.x

                                    else
                                        a.pos.x - h.pos.x
                                , y = 0.3 * (a.pos.y + 80 - h.pos.y)
                                }

                            else if d > 90 then
                                to

                            else if d < 60 then
                                Vec.scale (-0.4 / max 1 d) to

                            else
                                Vec.scale (0.15 / max 1 d) to

                        _ ->
                            -- go round anything in the way before heading up
                            if abs (lane s - h.pos.x) > 4 then
                                { x = lane s - h.pos.x, y = -4 }

                            else
                                { x = lane s - h.pos.x, y = -60 }

        gl =
            Vec.len goal

        v =
            Vec.add
                (if gl > 1 then
                    Vec.scale (1 / gl) goal

                 else
                    goal
                )
                (Vec.scale 3 threat)

        l =
            Vec.len v
    in
    if l < 0.01 then
        Step.still

    else if l > 1 then
        Vec.scale (1 / l) v

    else
        v


{-| The nearest x with nothing solid in the way just ahead.
-}
lane : GameState -> Float
lane s =
    let
        h =
            s.hero

        free x =
            not
                (List.any
                    (\b -> x + 6 > b.x && x - 6 < b.x + b.w && h.pos.y - 50 < b.y + b.h && h.pos.y + 10 > b.y)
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
        |> List.filter (\a -> a.age >= s.content.aliens.beamSteps && Step.onScreen s a.pos && a.kind /= Carrier && a.kind /= Trolley && a.kind /= Pupil && a.revealed || (a.kind == Carrier && Step.onScreen s a.pos))
        |> List.sortBy (\a -> Vec.dist a.pos s.hero.pos)
        |> List.head


{-| Walkers, turret pods and trolleys whose wave puts them inside something solid.
The camera height of a chained wave is taken from the wave it follows.
-}
groundSpawns : Content.Stage -> List ( String, Int, Content.Spawn )
groundSpawns stage =
    let
        camOf i =
            case List.drop i stage.waves |> List.head |> Maybe.map .trigger of
                Just (Content.At y) ->
                    y

                Just (Content.After j) ->
                    camOf j

                Nothing ->
                    0

        inside cam sp =
            let
                r =
                    Content.rulesFor sp.kind content.aliens

                y =
                    cam + sp.y
            in
            List.any (\b -> sp.x + r.w / 2 > b.x && sp.x - r.w / 2 < b.x + b.w && y + r.h / 2 > b.y && y - r.h / 2 < b.y + b.h) stage.solids
    in
    stage.waves
        |> List.indexedMap
            (\i w ->
                w.aliens
                    |> List.filter (\sp -> sp.kind /= Drone && sp.kind /= Carrier && inside (camOf i) sp)
                    |> List.map (\sp -> ( stage.name, i, sp ))
            )
        |> List.concat


{-| Nothing upright between him and the target.
-}
clearShot : GameState -> Vec.Vec -> Vec.Vec -> Bool
clearShot s from to =
    let
        d =
            Vec.dist from to

        n =
            max 1 (ceiling (d / 4))
    in
    List.range 1 n
        |> List.all
            (\i ->
                let
                    p =
                        Vec.add from (Vec.scale (toFloat i / toFloat n) (Vec.sub to from))
                in
                not (List.any (\b -> not b.low && p.x >= b.x && p.x < b.x + b.w && p.y >= b.y && p.y < b.y + b.h) s.content.stage.solids)
            )


{-| Every bullet pattern in the content that breaks the fairness rules, by name.
-}
unfair : List String
unfair =
    let
        a =
            content.aliens

        rules =
            [ ( "drone", a.drone ), ( "walker", a.walker ), ( "carrier", a.carrier ), ( "turret", a.turret ), ( "trolley", a.trolley ), ( "mimic", a.mimic ), ( "pupil", a.pupil ) ]
                |> List.filterMap (\( name, r ) -> Maybe.map (Tuple.pair name) r.fire)

        bosses =
            content.stages
                |> List.concatMap
                    (\st ->
                        List.filterMap identity
                            [ Maybe.map (\b -> ( st.name ++ " train", b.fire )) st.boss
                            , Maybe.map (\b -> ( st.name ++ " saucer", b.ring )) st.saucer
                            , Maybe.map (\b -> ( st.name ++ " chalk", b.chalk )) st.teacher
                            , Maybe.map (\b -> ( st.name ++ " fans", b.fan )) st.mothership
                            , Maybe.map (\b -> ( st.name ++ " rings", b.ring )) st.mothership
                            ]
                    )

        badFire ( name, f ) =
            if f.speed < 45 || f.speed > 70 || f.warn < 24 then
                Just name

            else
                Nothing

        badSpawns =
            content.stages
                |> List.concatMap (\st -> List.concatMap .aliens st.waves |> List.map (Tuple.pair st.name))
                |> List.filterMap
                    (\( name, sp ) ->
                        case sp.bulletSpeed of
                            Just v ->
                                if v < 45 || v > 70 then
                                    Just (name ++ " spawn")

                                else
                                    Nothing

                            Nothing ->
                                Nothing
                    )
    in
    List.filterMap badFire (rules ++ bosses) ++ badSpawns
