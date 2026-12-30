module Sim.Step exposing (Input, onScreen, slowFactor, step, still)

{-| One step of the rules, 1/60 of a second. Pure: the random state lives inside
the game state, and everything the outside world needs to know comes back as events.
-}

import Array
import Content exposing (AlienKind(..), Pattern(..), Solid, Trigger(..))
import Dict
import Set exposing (Set)
import Sim.Rng as Rng
import Sim.State as State exposing (Alien, Bullet, GameEvent(..), GameState, Phase(..), Shot, viewH, viewW)
import Sim.Vec as Vec exposing (Vec)


{-| The stick: a direction and a strength, as a vector no longer than 1. -}
type alias Input =
    { x : Float, y : Float }


still : Input
still =
    { x = 0, y = 0 }


type alias Out =
    ( GameState, List GameEvent )


andThen : (GameState -> Out) -> Out -> Out
andThen f ( s, evs ) =
    let
        ( s2, more ) =
            f s
    in
    ( s2, evs ++ more )


quiet : GameState -> Out
quiet s =
    ( s, [] )


step : Input -> GameState -> Out
step input state =
    case state.phase of
        Cleared ->
            quiet state

        Freed n ->
            if n <= 1 then
                ( { state | phase = Cleared }, [ StageCleared ] )

            else
                quiet { state | phase = Freed (n - 1) }

        _ ->
            if state.knockout > 0 then
                knockoutStep state

            else if state.freeze > 0 then
                quiet { state | freeze = state.freeze - 1 }

            else
                play input state


play : Input -> GameState -> Out
play input s =
    quiet { s | tick = s.tick + 1, stats = count s }
        |> andThen (moveHero input)
        |> andThen moveCamera
        |> andThen triggerWaves
        |> andThen reachCheckpoints
        |> andThen updateAliens
        |> andThen fireGun
        |> andThen moveShots
        |> andThen removeAliens
        |> andThen moveBullets
        |> andThen hurtHero
        |> andThen drinkBottles
        |> andThen ageDropped
        |> andThen clearWaves
        |> andThen rescue


count : GameState -> State.Stats
count s =
    let
        st =
            s.stats

        h =
            s.hero.hits
    in
    { st
        | steps = st.steps + 1
        , levelSteps = Array.set h (Maybe.withDefault 0 (Array.get h st.levelSteps) + 1) st.levelSteps
    }



-- GEOMETRY


type alias Box =
    { x : Float, y : Float, w : Float, h : Float }


overlaps : Box -> Box -> Bool
overlaps a b =
    a.x < b.x + b.w && b.x < a.x + a.w && a.y < b.y + b.h && b.y < a.y + a.h


solidBox : Solid -> Box
solidBox s =
    { x = s.x, y = s.y, w = s.w, h = s.h }


blocked : List Solid -> Box -> Bool
blocked solids box =
    List.any (\s -> overlaps (solidBox s) box) solids


{-| Bullets and shots stop at anything upright. -}
inWall : List Solid -> Vec -> Bool
inWall solids p =
    List.any (\s -> not s.low && p.x >= s.x && p.x < s.x + s.w && p.y >= s.y && p.y < s.y + s.h) solids


heroBody : GameState -> Vec -> Box
heroBody s p =
    let
        r =
            s.content.hero
    in
    { x = p.x - r.bodyW / 2, y = p.y + r.bodyDy - r.bodyH / 2, w = r.bodyW, h = r.bodyH }


onScreen : GameState -> Vec -> Bool
onScreen s p =
    p.x >= 0 && p.x <= viewW && p.y >= s.camY && p.y <= s.camY + viewH


{-| Beamed down and in view: something to shoot at. -}
targetable : GameState -> Alien -> Bool
targetable s a =
    a.age >= s.content.aliens.beamSteps && onScreen s a.pos


clampF : Float -> Float -> Float -> Float
clampF lo hi =
    max lo << min hi



-- HERO


moveHero : Input -> GameState -> Out
moveHero input s =
    let
        r =
            s.content.hero

        h =
            s.hero

        strength =
            min 1 (Vec.len input)
    in
    if strength < r.deadzone then
        quiet { s | hero = { h | moving = False } }

    else
        let
            a =
                Vec.angleOf input

            back =
                s.debug.stepBack
                    && abs (Vec.angleDiff (toFloat h.facing * 45) a)
                    > 112.5
                    && strength
                    < r.gentlePull

            ( facing, speed ) =
                if back then
                    ( h.facing, r.speed * r.backSpeed * strength / r.gentlePull )

                else
                    ( modBy 8 (round (a / 45)), r.speed * strength )

            d =
                Vec.fromAngle a (speed / 60)

            solids =
                s.content.stage.solids

            tryX =
                { x = clampF 8 (viewW - 8) (h.pos.x + d.x), y = h.pos.y }

            px =
                if blocked solids (heroBody s tryX) then
                    h.pos

                else
                    tryX

            tryY =
                { px | y = clampF (s.camY + 12) (min (s.camY + viewH - 12) (s.content.stage.length - 12)) (px.y + d.y) }

            p =
                if blocked solids (heroBody s tryY) then
                    px

                else
                    tryY
        in
        quiet { s | hero = { h | pos = p, facing = facing, moving = True, walk = h.walk + 1 } }


moveCamera : GameState -> Out
moveCamera s =
    let
        target =
            s.hero.pos.y - s.content.stage.follow

        floorY =
            Maybe.withDefault 0 s.lock
    in
    quiet { s | camY = min s.camY target |> max floorY |> max 0 }



-- WAVES


triggerWaves : GameState -> Out
triggerWaves s =
    s.content.stage.waves
        |> List.indexedMap Tuple.pair
        |> List.foldl
            (\( i, wave ) ( st, evs ) ->
                let
                    due =
                        not (Set.member i st.fired)
                            && (case wave.trigger of
                                    At y ->
                                        st.camY <= y

                                    After j ->
                                        Set.member j st.cleared
                               )
                in
                if due then
                    let
                        ( st2, more ) =
                            spawnWave i wave st
                    in
                    ( st2, evs ++ more )

                else
                    ( st, evs )
            )
            ( s, [] )


spawnWave : Int -> Content.Wave -> GameState -> Out
spawnWave i wave s =
    let
        ( aliens, ( rng, nextId ) ) =
            List.foldl
                (\sp ( acc, ( g, id ) ) ->
                    let
                        rules =
                            Content.rulesFor sp.kind s.content.aliens

                        ( f, g2 ) =
                            Rng.float g

                        every =
                            Maybe.withDefault (rules.fire |> Maybe.map .every |> Maybe.withDefault 0) sp.every

                        pos =
                            { x = sp.x, y = s.camY + sp.y }
                    in
                    ( { id = id
                      , kind = sp.kind
                      , pos = pos
                      , home = pos
                      , hp = rules.hp
                      , fireIn = every // 2 + round (f * toFloat every / 2)
                      , every = every
                      , bulletSpeed = sp.bulletSpeed
                      , harmless = sp.harmless
                      , wave = i
                      , age = 0
                      , flash = 0
                      , dir =
                            if sp.x < viewW / 2 then
                                1

                            else
                                -1
                      }
                        :: acc
                    , ( g2, id + 1 )
                    )
                )
                ( [], ( s.rng, s.nextId ) )
                wave.aliens
    in
    ( { s
        | aliens = s.aliens ++ List.reverse aliens
        , fired = Set.insert i s.fired
        , rng = rng
        , nextId = nextId
        , lock =
            if wave.lock then
                Just s.camY

            else
                s.lock
      }
    , List.map (\a -> Beamed a.pos) aliens
    )


{-| Waves the camera has already passed at this height, and the ones that follow
them: a knockout never brings those back.
-}
behind : GameState -> Float -> Set Int
behind s camY =
    s.content.stage.waves
        |> List.indexedMap Tuple.pair
        |> List.foldl
            (\( i, wave ) acc ->
                case wave.trigger of
                    At y ->
                        if y > camY then
                            Set.insert i acc

                        else
                            acc

                    After j ->
                        if Set.member j acc then
                            Set.insert i acc

                        else
                            acc
            )
            Set.empty


clearWaves : GameState -> Out
clearWaves s =
    let
        alive =
            List.map .wave s.aliens |> Set.fromList

        cleared =
            Set.union s.cleared (Set.diff s.fired alive)

        pending =
            s.content.stage.waves
                |> List.indexedMap Tuple.pair
                |> List.any
                    (\( i, w ) ->
                        case w.trigger of
                            After j ->
                                not (Set.member i s.fired) && Set.member j s.fired

                            At _ ->
                                False
                    )

        lock =
            if List.isEmpty s.aliens && not pending then
                Nothing

            else
                s.lock
    in
    quiet { s | cleared = cleared, lock = lock }


reachCheckpoints : GameState -> Out
reachCheckpoints s =
    let
        next =
            s.checkpoint.index + 1
    in
    case List.drop next s.content.stage.checkpoints |> List.head of
        Just cp ->
            if s.hero.pos.y <= cp.y then
                quiet { s | checkpoint = { index = next, drunk = s.drunk } }

            else
                quiet s

        Nothing ->
            quiet s



-- ALIENS


slowFactor : GameState -> Float
slowFactor s =
    let
        rules =
            s.content.aliens

        n =
            Dict.get s.checkpoint.index s.koCounts |> Maybe.withDefault 0
    in
    if n >= rules.quietAfter then
        max rules.quietFloor (1 - rules.quietStep * toFloat (n - rules.quietAfter + 1))

    else
        1


updateAliens : GameState -> Out
updateAliens s =
    let
        ( aliens, bullets, evs ) =
            List.foldr
                (\a ( acc, bs, es ) ->
                    let
                        ( a2, newBullets ) =
                            updateAlien s (List.length bs) a
                    in
                    ( a2 :: acc
                    , newBullets ++ bs
                    , if List.isEmpty newBullets then
                        es

                      else
                        AlienShot a2.pos :: es
                    )
                )
                ( [], s.bullets, [] )
                s.aliens
    in
    ( { s | aliens = aliens, bullets = bullets }, evs )


updateAlien : GameState -> Int -> Alien -> ( Alien, List Bullet )
updateAlien s bulletCount a0 =
    let
        a =
            { a0 | age = a0.age + 1, flash = max 0 (a0.flash - 1) }

        rules =
            Content.rulesFor a.kind s.content.aliens
    in
    if a.age < s.content.aliens.beamSteps then
        ( a, [] )

    else
        let
            warning =
                case rules.fire of
                    Just f ->
                        not a.harmless && a.fireIn <= f.warn

                    Nothing ->
                        False

            moved =
                { a | pos = move s rules warning a }
        in
        case rules.fire of
            Nothing ->
                ( moved, [] )

            Just f ->
                if moved.harmless then
                    ( moved, [] )

                else
                    fire s bulletCount f moved


move : GameState -> Content.AlienRules -> Bool -> Alien -> Vec
move s rules warning a =
    case a.kind of
        Drone ->
            { x = a.home.x + rules.drift * sin (2 * pi * toFloat a.age / rules.driftPeriod)
            , y = a.home.y + 2 * sin (toFloat a.age / 30)
            }

        Walker ->
            if warning then
                a.pos

            else
                let
                    toHero =
                        Vec.sub s.hero.pos a.pos

                    d =
                        Vec.len toHero

                    v =
                        if d < 1 then
                            { x = 0, y = 0 }

                        else
                            Vec.scale (rules.speed / 60 / d) toHero

                    box p =
                        { x = p.x - rules.w / 2, y = p.y, w = rules.w, h = rules.h / 2 }

                    solids =
                        s.content.stage.solids

                    tx =
                        { x = a.pos.x + v.x, y = a.pos.y }

                    px =
                        if blocked solids (box tx) then
                            a.pos

                        else
                            tx

                    ty =
                        { px | y = px.y + v.y }
                in
                if blocked solids (box ty) then
                    px

                else
                    ty

        Carrier ->
            { x = a.pos.x + a.dir * rules.speed / 60, y = a.pos.y }


fire : GameState -> Int -> Content.Fire -> Alien -> ( Alien, List Bullet )
fire s bulletCount f a =
    let
        next =
            a.fireIn - 1

        visible =
            onScreen s a.pos

        clear =
            Vec.dist a.pos s.hero.pos > 24
    in
    if next == f.warn && not visible then
        -- the warning only starts where he can see it
        ( { a | fireIn = f.warn + 1 }, [] )

    else if next > 0 then
        ( { a | fireIn = next }, [] )

    else if visible && clear && bulletCount < s.content.stage.bulletCap then
        ( { a | fireIn = a.every }
        , pattern s f a |> List.take (s.content.stage.bulletCap - bulletCount)
        )

    else
        ( { a | fireIn = f.warn + 20 }, [] )


pattern : GameState -> Content.Fire -> Alien -> List Bullet
pattern s f a =
    let
        aim =
            Vec.angleOf (Vec.sub s.hero.pos a.pos)

        speed =
            Maybe.withDefault f.speed a.bulletSpeed * slowFactor s / 60

        angles =
            case f.pattern of
                Aimed ->
                    List.repeat f.count aim

                Fan ->
                    List.range 0 (f.count - 1)
                        |> List.map (\i -> aim + (toFloat i - toFloat (f.count - 1) / 2) * f.spread)

                Ring ->
                    List.range 0 (f.count - 1)
                        |> List.map (\i -> toFloat a.age * 3 + toFloat i * 360 / toFloat f.count)
    in
    List.map (\ang -> { pos = a.pos, vel = Vec.fromAngle ang speed }) angles


removeAliens : GameState -> Out
removeAliens s =
    let
        gone a =
            a.hp <= 0 || a.pos.x < -24 || a.pos.x > viewW + 24 || a.pos.y > s.camY + viewH + 40

        ( dead, alive ) =
            List.partition gone s.aliens

        killed =
            List.filter (\a -> a.hp <= 0) dead

        drops =
            killed
                |> List.filter (\a -> a.kind == Carrier)
                |> List.map (\a -> { pos = a.pos, life = s.content.hero.droppedLife })
    in
    ( { s | aliens = alive, dropped = s.dropped ++ drops }
    , List.map (\a -> AlienDown a.kind a.pos) killed ++ List.map (\d -> BottleDropped d.pos) drops
    )



-- HIS GUN


fireGun : GameState -> Out
fireGun s =
    let
        h =
            s.hero

        cooldown =
            h.cooldown - 1

        anyTarget =
            List.any (targetable s) s.aliens
    in
    if cooldown > 0 then
        quiet { s | hero = { h | cooldown = cooldown } }

    else if h.burst > 0 || anyTarget then
        let
            g =
                State.gun s
        in
        ( { s
            | shots = s.shots ++ volley s
            , hero =
                { h
                    | cooldown =
                        if h.burst > 1 then
                            s.content.hero.burstGap

                        else
                            g.interval
                    , burst = max 0 (h.burst - 1)
                }
          }
        , [ Fired h.hits ]
        )

    else
        quiet { s | hero = { h | cooldown = 0 } }


volley : GameState -> List Shot
volley s =
    let
        r =
            s.content.hero

        h =
            s.hero

        g =
            State.gun s

        base =
            toFloat h.facing * 45

        bend =
            if s.debug.aimHelp then
                s.aliens
                    |> List.filter (targetable s)
                    |> List.map (\a -> ( Vec.angleDiff base (Vec.angleOf (Vec.sub a.pos h.pos)), Vec.dist a.pos h.pos ))
                    |> List.filter (\( d, _ ) -> abs d <= r.aimCone)
                    |> List.sortBy Tuple.second
                    |> List.head
                    |> Maybe.map (\( d, _ ) -> clampF -r.aimBend r.aimBend d)
                    |> Maybe.withDefault 0

            else
                0

        muzzle =
            Vec.add h.pos (Vec.fromAngle base 6)
    in
    List.map
        (\spec ->
            { pos = Vec.add muzzle (Vec.fromAngle (base + 90) spec.offset)
            , vel = Vec.fromAngle (base + bend + spec.angle) (r.shotSpeed / 60)
            , damage = spec.damage
            , pierce = g.pierce
            , homing = g.homing
            , hit = []
            , level = h.hits
            }
        )
        g.shots


moveShots : GameState -> Out
moveShots s =
    let
        solids =
            s.content.stage.solids

        targets =
            List.filter (targetable s) s.aliens

        ( shots, aliens, evs ) =
            List.foldl
                (\shot ( keep, als, es ) ->
                    let
                        steered =
                            if shot.homing then
                                home s targets shot

                            else
                                shot

                        moved =
                            { steered | pos = Vec.add steered.pos steered.vel }

                        p =
                            moved.pos
                    in
                    if p.x < -8 || p.x > viewW + 8 || p.y < s.camY - 8 || p.y > s.camY + viewH + 8 then
                        ( keep, als, es )

                    else if inWall solids p then
                        ( keep, als, Clink p :: es )

                    else
                        case hitAlien s moved als of
                            Nothing ->
                                ( moved :: keep, als, es )

                            Just a ->
                                let
                                    als2 =
                                        List.map
                                            (\x ->
                                                if x.id == a.id then
                                                    { x | hp = x.hp - moved.damage, flash = 4 }

                                                else
                                                    x
                                            )
                                            als
                                in
                                if moved.pierce then
                                    ( { moved | hit = a.id :: moved.hit } :: keep, als2, AlienHurt p :: es )

                                else
                                    ( keep, als2, AlienHurt p :: es )
                )
                ( [], s.aliens, [] )
                s.shots
    in
    ( { s | shots = List.reverse shots, aliens = aliens }, evs )


hitAlien : GameState -> Shot -> List Alien -> Maybe Alien
hitAlien s shot aliens =
    aliens
        |> List.filter
            (\a ->
                let
                    rules =
                        Content.rulesFor a.kind s.content.aliens
                in
                a.hp
                    > 0
                    && a.age
                    >= s.content.aliens.beamSteps
                    && not (List.member a.id shot.hit)
                    && abs (shot.pos.x - a.pos.x)
                    < rules.w / 2 + 2
                    && abs (shot.pos.y - a.pos.y)
                    < rules.h / 2 + 3
            )
        |> List.head


home : GameState -> List Alien -> Shot -> Shot
home s targets shot =
    case targets |> List.sortBy (\a -> Vec.dist a.pos shot.pos) |> List.head of
        Nothing ->
            shot

        Just a ->
            let
                current =
                    Vec.angleOf shot.vel

                wanted =
                    Vec.angleOf (Vec.sub a.pos shot.pos)

                turn =
                    clampF -s.content.hero.homingTurn s.content.hero.homingTurn (Vec.angleDiff current wanted)
            in
            { shot | vel = Vec.fromAngle (current + turn) (Vec.len shot.vel) }


moveBullets : GameState -> Out
moveBullets s =
    let
        solids =
            s.content.stage.solids

        keep b =
            b.pos.x > -8 && b.pos.x < viewW + 8 && b.pos.y > s.camY - 8 && b.pos.y < s.camY + viewH + 8 && not (inWall solids b.pos)
    in
    quiet { s | bullets = s.bullets |> List.map (\b -> { b | pos = Vec.add b.pos b.vel }) |> List.filter keep }



-- GETTING HIT


hurtHero : GameState -> Out
hurtHero s =
    let
        h =
            s.hero

        r =
            s.content.hero

        reach =
            r.hitbox / 2 + 3

        byBullet =
            List.any (\b -> abs (b.pos.x - h.pos.x) < reach && abs (b.pos.y - h.pos.y) < reach) s.bullets

        byTouch =
            List.any
                (\a ->
                    let
                        ar =
                            Content.rulesFor a.kind s.content.aliens
                    in
                    a.age >= s.content.aliens.beamSteps && abs (a.pos.x - h.pos.x) < ar.w / 2 + r.hitbox / 2 && abs (a.pos.y - h.pos.y) < ar.h / 2 + r.hitbox / 2
                )
                s.aliens
    in
    if h.safeFor > 0 then
        quiet { s | hero = { h | safeFor = h.safeFor - 1 } }

    else if s.debug.invincible || not (byBullet || byTouch) then
        quiet s

    else
        let
            hits =
                h.hits + 1
        in
        if hits >= r.knockoutHits then
            let
                st =
                    s.stats
            in
            ( { s
                | hero = { h | hits = hits }
                , knockout = r.knockoutSteps
                , stats = { st | knockouts = st.knockouts + 1 }
                , koCounts = Dict.update s.checkpoint.index (\n -> Just (Maybe.withDefault 0 n + 1)) s.koCounts
              }
            , [ KnockedOut h.pos ]
            )

        else
            let
                ( popped, kept ) =
                    List.partition (\b -> Vec.dist b.pos h.pos <= r.popRadius) s.bullets
            in
            ( { s
                | hero = { h | hits = hits, safeFor = r.safeSteps, burst = r.burstVolleys, cooldown = 0 }
                , freeze = r.freezeSteps
                , bullets = kept
              }
            , [ HeroHit hits h.pos, BulletsPopped (List.map .pos popped) ]
            )


knockoutStep : GameState -> Out
knockoutStep s =
    let
        left =
            s.knockout - 1
    in
    if left == s.content.hero.knockoutSteps // 2 then
        ( respawn { s | knockout = left }, [ Respawned ] )

    else
        quiet { s | knockout = left }


respawn : GameState -> GameState
respawn s =
    let
        stage =
            s.content.stage

        cp =
            List.drop s.checkpoint.index stage.checkpoints
                |> List.head
                |> Maybe.withDefault { x = 96, y = stage.length - 80 }

        camY =
            clampF 0 (stage.length - viewH) (cp.y - stage.follow)

        passed =
            behind s camY

        h =
            s.hero
    in
    { s
        | hero = { h | pos = cp, hits = 0, safeFor = 60, cooldown = 0, burst = 0, facing = 6, moving = False }
        , camY = camY
        , aliens = []
        , bullets = []
        , shots = []
        , dropped = []
        , lock = Nothing
        , fired = passed
        , cleared = passed
        , drunk = s.checkpoint.drunk
        , phase = Playing
    }



-- BOTTLES


drinkBottles : GameState -> Out
drinkBottles s =
    let
        h =
            s.hero

        r =
            s.content.hero

        near p =
            Vec.dist p h.pos <= r.drinkRadius + 6

        st =
            s.stats

        drink s2 p =
            ( { s2 | hero = { h | hits = 0 }, stats = { st | drinks = st.drinks + 1 } }, [ BottleDrunk p ] )
    in
    if h.hits == 0 then
        quiet s

    else
        case List.filter (\( _, p ) -> near p) (State.placedBottles s) |> List.head of
            Just ( i, p ) ->
                drink { s | drunk = Set.insert i s.drunk } p

            Nothing ->
                case List.partition (\d -> near d.pos) s.dropped of
                    ( d :: _, rest ) ->
                        drink { s | dropped = rest } d.pos

                    ( [], _ ) ->
                        quiet s


ageDropped : GameState -> Out
ageDropped s =
    quiet { s | dropped = s.dropped |> List.map (\d -> { d | life = d.life - 1 }) |> List.filter (\d -> d.life > 0) }



-- RESCUE


rescue : GameState -> Out
rescue s =
    let
        r =
            s.content.stage.rescue

        allDone =
            Set.size s.cleared == List.length s.content.stage.waves && List.isEmpty s.aliens
    in
    case s.phase of
        Playing ->
            if allDone then
                quiet { s | phase = Rescue { x = r.x, y = r.y } }

            else
                quiet s

        Rescue p ->
            let
                p2 =
                    { p | y = min r.to (p.y + 0.5) }
            in
            if Vec.dist p2 s.hero.pos < 14 then
                ( { s | phase = Freed 180 }, [ Freeing p2 ] )

            else
                quiet { s | phase = Rescue p2 }

        _ ->
            quiet s
