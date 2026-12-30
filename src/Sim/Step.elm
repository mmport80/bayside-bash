module Sim.Step exposing (Input, laneTop, motherBox, onScreen, slowFactor, step, still)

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


{-| The stick: a direction and a strength, as a vector no longer than 1.
-}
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
        |> andThen updateBoss
        |> andThen updateSaucer
        |> andThen updateTeacher
        |> andThen updateMothership
        |> andThen fireGun
        |> andThen moveShots
        |> andThen removeAliens
        |> andThen moveBullets
        |> andThen toyTrain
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


{-| Bullets and shots stop at anything upright.
-}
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


{-| Beamed down and in view: something to shoot at.
-}
targetable : GameState -> Alien -> Bool
targetable s a =
    not (blocks a) && a.age >= s.content.aliens.beamSteps && onScreen s a.pos


{-| Trolleys, pupils and mimics still pretending to be bins can't be hurt: they stop
bullets and shots like a wall.
-}
blocks : Alien -> Bool
blocks a =
    a.kind == Trolley || a.kind == Pupil || not a.revealed


{-| Something that can't be hurt is in the way. Alien bullets pass pupils and
mimics, which fire them; trolleys stop everything.
-}
blockerAt : (Alien -> Bool) -> GameState -> Vec -> Bool
blockerAt which s p =
    List.any
        (\a ->
            let
                r =
                    Content.rulesFor a.kind s.content.aliens
            in
            which a && a.hp > 0 && a.age >= s.content.aliens.beamSteps && abs (p.x - a.pos.x) < r.w / 2 && abs (p.y - a.pos.y) < r.h / 2
        )
        s.aliens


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
                      , age =
                            -- a mimic is already there, dressed as a bin
                            if sp.kind == Mimic then
                                s.content.aliens.beamSteps

                            else
                                0
                      , flash = 0
                      , dir =
                            if sp.x < viewW / 2 then
                                1

                            else
                                -1
                      , revealed = sp.kind /= Mimic
                      , volleys = 0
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

        bossAlive =
            s.boss /= Nothing || s.saucer /= Nothing || s.teacher /= Nothing || s.mothership /= Nothing

        lock =
            if List.isEmpty s.aliens && not pending && not bossAlive then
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
                    , (if a2.revealed && not a.revealed then
                        [ MimicWoke a2.pos ]

                       else
                        []
                      )
                        ++ (if List.isEmpty newBullets then
                                es

                            else
                                AlienShot a2.pos :: es
                           )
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

    else if not a.revealed then
        -- a mimic opens its eye when he comes close, and warns before it fires
        if Vec.dist a.pos s.hero.pos < rules.reveal && onScreen s a.pos then
            ( { a | revealed = True, fireIn = (rules.fire |> Maybe.map .warn |> Maybe.withDefault 0) + 1 }, [] )

        else
            ( a, [] )

    else
        let
            warning =
                case rules.fire of
                    Just f ->
                        not a.harmless && a.fireIn <= f.warn

                    Nothing ->
                        False

            p =
                move s rules warning a

            crashed =
                a.kind == Trolley && blocked s.content.stage.solids { x = p.x - rules.w / 2, y = p.y - rules.h / 2, w = rules.w, h = rules.h }

            moved =
                if crashed then
                    { a | hp = 0 }

                else
                    { a | pos = p }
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

        Turret ->
            a.pos

        Mimic ->
            a.pos

        Pupil ->
            { x = a.home.x, y = a.home.y + toFloat (round (sin (toFloat (a.age + a.id * 13) / 20))) }

        Trolley ->
            -- the saucer's trolleys (dir 0) roll down towards him; the others across
            if a.dir == 0 then
                { x = a.pos.x, y = a.pos.y + rules.speed / 60 }

            else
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
        let
            rules =
                Content.rulesFor a.kind s.content.aliens

            first =
                if a.volleys == 0 && rules.burst > 0 then
                    { f | count = rules.burst, spread = f.spread * 0.6 }

                else
                    f
        in
        ( { a | fireIn = a.every, volleys = a.volleys + 1 }
        , pattern s first a |> List.take (s.content.stage.bulletCap - bulletCount)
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
            a.hp <= 0 || a.pos.x < -24 || a.pos.x > viewW + 24 || a.pos.y > s.camY + viewH + 16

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
            List.any (targetable s) s.aliens || bossPoint s h.pos /= Nothing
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
                targetPoints s h.pos
                    |> List.map (\p -> ( Vec.angleDiff base (Vec.angleOf (Vec.sub p h.pos)), Vec.dist p h.pos ))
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

        targets p =
            targetPoints s p

        ( ( shots, aliens, evs ), bossDamage ) =
            List.foldl
                (\shot ( ( keep, als, es ), dmg ) ->
                    let
                        steered =
                            if shot.homing then
                                home s (targets shot.pos) shot

                            else
                                shot

                        moved =
                            { steered | pos = Vec.add steered.pos steered.vel }

                        p =
                            moved.pos
                    in
                    if p.x < -8 || p.x > viewW + 8 || p.y < s.camY - 8 || p.y > s.camY + viewH + 8 then
                        ( ( keep, als, es ), dmg )

                    else if inWall solids p || blockerAt blocks s p then
                        ( ( keep, als, Clink p :: es ), dmg )

                    else
                        case hitAlien s moved als of
                            Nothing ->
                                if hitsBoss s p then
                                    ( ( keep, als, AlienHurt p :: es ), dmg + moved.damage )

                                else
                                    ( ( moved :: keep, als, es ), dmg )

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
                                    ( ( { moved | hit = a.id :: moved.hit } :: keep, als2, AlienHurt p :: es ), dmg )

                                else
                                    ( ( keep, als2, AlienHurt p :: es ), dmg )
                )
                ( ( [], s.aliens, [] ), 0 )
                s.shots

        hurt b =
            if bossDamage > 0 then
                { b | hp = b.hp - bossDamage, flash = 4 }

            else
                b
    in
    ( { s | shots = List.reverse shots, aliens = aliens, boss = Maybe.map hurt s.boss, saucer = Maybe.map hurt s.saucer, teacher = Maybe.map hurt s.teacher, mothership = Maybe.map hurt s.mothership }, evs )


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
                    && not (blocks a)
                    && a.age
                    >= s.content.aliens.beamSteps
                    && not (List.member a.id shot.hit)
                    && abs (shot.pos.x - a.pos.x)
                    < rules.w
                    / 2
                    + 2
                    && abs (shot.pos.y - a.pos.y)
                    < rules.h
                    / 2
                    + 3
            )
        |> List.head


home : GameState -> List Vec -> Shot -> Shot
home s targets shot =
    case targets |> List.sortBy (\p -> Vec.dist p shot.pos) |> List.head of
        Nothing ->
            shot

        Just target ->
            let
                current =
                    Vec.angleOf shot.vel

                wanted =
                    Vec.angleOf (Vec.sub target shot.pos)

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
            b.pos.x > -8 && b.pos.x < viewW + 8 && b.pos.y > s.camY - 8 && b.pos.y < s.camY + viewH + 8 && not (inWall solids b.pos) && not (blockerAt (\a -> a.kind == Trolley) s b.pos)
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
                    a.revealed && a.age >= s.content.aliens.beamSteps && abs (a.pos.x - h.pos.x) < ar.w / 2 + r.hitbox / 2 && abs (a.pos.y - h.pos.y) < ar.h / 2 + r.hitbox / 2
                )
                s.aliens
    in
    if h.safeFor > 0 then
        quiet { s | hero = { h | safeFor = h.safeFor - 1 } }

    else if s.debug.invincible || not (byBullet || byTouch || byTrain s) then
        quiet s

    else
        let
            hits =
                h.hits + 1
        in
        if hits >= r.knockoutHits && State.helper s == "C" && not s.saved then
            -- C steps in: no knockout, and he keeps the best gun
            ( { s
                | hero = { h | hits = r.knockoutHits - 1, safeFor = r.safeSteps * 2, burst = r.burstVolleys, cooldown = 0 }
                , freeze = r.freezeSteps
                , bullets = List.filter (\b -> Vec.dist b.pos h.pos > r.popRadius * 2) s.bullets
                , saved = True
              }
            , [ SavedByC h.pos ]
            )

        else if hits >= r.knockoutHits then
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
        , boss = Nothing
        , saucer = Nothing
        , teacher = Nothing
        , mothership = Maybe.map2 keepPhase stage.mothership s.mothership
        , toyTrain = Nothing
        , trainIn = s.content.hero.helpers.trainEvery
    }


{-| J blows his whistle every so often, once there are bullets about, and his toy
train runs across the screen just above him, sweeping up the bullets in its way.
-}
toyTrain : GameState -> Out
toyTrain s =
    let
        r =
            s.content.hero.helpers
    in
    if State.helper s /= "J" || s.phase /= Playing then
        quiet s

    else
        case s.toyTrain of
            Nothing ->
                if s.trainIn > 0 then
                    quiet { s | trainIn = s.trainIn - 1 }

                else if List.isEmpty s.bullets then
                    quiet s

                else
                    ( { s | toyTrain = Just { x = -4, y = clampF (s.camY + 40) (s.camY + viewH - 20) (s.hero.pos.y - 34) } }, [ Whistle ] )

            Just p0 ->
                let
                    p =
                        { p0 | x = p0.x + r.trainSpeed }

                    swept b =
                        abs (b.pos.y - p.y) < r.trainReach && b.pos.x < p.x + 4 && b.pos.x > p.x - r.trainLength

                    ( gone, kept ) =
                        List.partition swept s.bullets
                in
                if p.x - r.trainLength > viewW then
                    quiet { s | toyTrain = Nothing, trainIn = r.trainEvery }

                else
                    ( { s | toyTrain = Just p, bullets = kept }
                    , if List.isEmpty gone then
                        []

                      else
                        [ BulletsPopped (List.map .pos gone) ]
                    )


{-| After a knockout the mothership waits above the roofs with the health its
current phase began with, so a phase once won stays won.
-}
keepPhase : Content.MothershipSpec -> State.Mothership -> State.Mothership
keepPhase spec m =
    { m | hp = spec.hp * toFloat (3 - m.phase) / 3, mode = State.Descending, timer = 120, fanIn = 0, ringIn = 0, flash = 0 }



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

        bossBeaten =
            (s.content.stage.boss == Nothing && s.content.stage.saucer == Nothing && s.content.stage.teacher == Nothing && s.content.stage.mothership == Nothing) || s.bossDone

        allDone =
            Set.size s.cleared == List.length s.content.stage.waves && List.isEmpty s.aliens && bossBeaten
    in
    case s.phase of
        Playing ->
            case ( allDone, s.content.stage.mothership ) of
                ( True, Just spec ) ->
                    -- the family is already at the door: the ending is the finisher
                    quiet { s | phase = Freed spec.finisherSteps }

                ( True, Nothing ) ->
                    quiet { s | phase = Rescue { x = r.x, y = r.y } }

                _ ->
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



-- THE TRAIN


updateBoss : GameState -> Out
updateBoss s =
    case ( s.content.stage.boss, s.boss ) of
        ( Nothing, _ ) ->
            quiet s

        ( Just spec, Nothing ) ->
            if not s.bossDone && s.camY <= spec.at then
                ( { s
                    | boss = Just { hp = spec.hp, x = -spec.length - 20, mode = State.Warning State.Racing, timer = spec.warnSteps, fireIn = spec.fire.every, flash = 0 }
                    , lock = Just s.camY
                  }
                , [ TrainHorn ]
                )

            else
                quiet s

        ( Just spec, Just b0 ) ->
            let
                b =
                    { b0 | flash = max 0 (b0.flash - 1) }

                offRight =
                    b.x > viewW + 20

                start =
                    -spec.length - 20

                set b2 =
                    { s | boss = Just b2 }
            in
            if b.hp <= 0 && b.mode /= State.Stunned then
                ( { s | boss = Just { b | mode = State.Stunned, hp = 0 }, bossDone = True, bullets = [], aliens = [] }
                , [ BossStunned { x = b.x + spec.length / 2, y = spec.trackY } ]
                )

            else
                case b.mode of
                    State.Warning next ->
                        if b.timer <= 1 then
                            quiet (set { b | mode = next, x = start })

                        else
                            quiet (set { b | timer = b.timer - 1 })

                    State.Racing ->
                        if offRight then
                            ( set { b | mode = State.Warning State.Arriving, timer = spec.warnSteps }, [ TrainHorn ] )

                        else
                            quiet (set { b | x = b.x + spec.raceSpeed / 60 })

                    State.Arriving ->
                        if b.x >= -0.5 then
                            quiet (set { b | x = 0, mode = State.Stopped, timer = spec.stopSteps, fireIn = spec.fire.every // 2 })

                        else
                            quiet (set { b | x = b.x + max 0.8 (-b.x * 0.05) })

                    State.Stopped ->
                        if b.timer <= 0 then
                            quiet (set { b | mode = State.Leaving })

                        else if b.fireIn <= 1 then
                            let
                                bullets =
                                    doorFans s spec b |> List.take (s.content.stage.bulletCap - List.length s.bullets)
                            in
                            ( { s | boss = Just { b | timer = b.timer - 1, fireIn = spec.fire.every }, bullets = s.bullets ++ bullets }
                            , if List.isEmpty bullets then
                                []

                              else
                                [ AlienShot { x = b.x + spec.length / 2, y = spec.trackY } ]
                            )

                        else
                            quiet (set { b | timer = b.timer - 1, fireIn = b.fireIn - 1 })

                    State.Leaving ->
                        if offRight then
                            ( set { b | mode = State.Warning State.Racing, timer = spec.warnSteps }, [ TrainHorn ] )

                        else
                            quiet (set { b | x = b.x + 0.8 + b.x * 0.05 })

                    State.Stunned ->
                        quiet s


doorFans : GameState -> Content.BossSpec -> State.Boss -> List Bullet
doorFans s spec b =
    let
        f =
            spec.fire

        speed =
            f.speed * slowFactor s / 60
    in
    spec.doors
        |> List.map (\d -> { x = b.x + d, y = spec.trackY + spec.height / 2 + 2 })
        |> List.filter (\p -> onScreen s p && Vec.dist p s.hero.pos > 24)
        |> List.concatMap
            (\p ->
                let
                    aim =
                        Vec.angleOf (Vec.sub s.hero.pos p)
                in
                List.range 0 (f.count - 1)
                    |> List.map (\i -> { pos = p, vel = Vec.fromAngle (aim + (toFloat i - toFloat (f.count - 1) / 2) * f.spread) speed })
            )


{-| The train is dangerous and can be hurt while it is on the tracks in view.
-}
activeBoss : GameState -> Maybe ( Content.BossSpec, State.Boss )
activeBoss s =
    case ( s.content.stage.boss, s.boss ) of
        ( Just spec, Just b ) ->
            case b.mode of
                State.Warning _ ->
                    Nothing

                State.Stunned ->
                    Nothing

                _ ->
                    if b.x + spec.length > 4 && b.x < viewW - 4 then
                        Just ( spec, b )

                    else
                        Nothing

        _ ->
            Nothing


trainBox : Content.BossSpec -> State.Boss -> Box
trainBox spec b =
    { x = b.x, y = spec.trackY - spec.height / 2, w = spec.length, h = spec.height }


hitsBoss : GameState -> Vec -> Bool
hitsBoss s p =
    case activeBoss s of
        Just ( spec, b ) ->
            overlaps (trainBox spec b) { x = p.x, y = p.y, w = 1, h = 1 }

        Nothing ->
            case otherBoss s of
                Just box ->
                    overlaps box { x = p.x, y = p.y, w = 1, h = 1 }

                Nothing ->
                    False


byTrain : GameState -> Bool
byTrain s =
    case activeBoss s of
        Just ( spec, b ) ->
            overlaps (trainBox spec b) { x = s.hero.pos.x - 4, y = s.hero.pos.y - 4, w = 8, h = 14 }

        Nothing ->
            False


{-| The nearest point of the train to aim at, if it can be hurt.
-}
bossPoint : GameState -> Vec -> Maybe Vec
bossPoint s from =
    case activeBoss s of
        Just ( spec, b ) ->
            Just { x = clampF (max (b.x + 6) 6) (min (b.x + spec.length - 6) (viewW - 6)) from.x, y = spec.trackY }

        Nothing ->
            otherBoss s |> Maybe.map (\b -> { x = clampF (b.x + 4) (b.x + b.w - 4) from.x, y = b.y + b.h * 0.6 })


targetPoints : GameState -> Vec -> List Vec
targetPoints s from =
    (s.aliens |> List.filter (targetable s) |> List.map .pos)
        ++ (bossPoint s from |> Maybe.map List.singleton |> Maybe.withDefault [])



-- THE SAUCER ON THE SHOPS' ROOF


updateSaucer : GameState -> Out
updateSaucer s =
    case ( s.content.stage.saucer, s.saucer ) of
        ( Nothing, _ ) ->
            quiet s

        ( Just spec, Nothing ) ->
            if not s.bossDone && s.camY <= spec.at then
                ( { s
                    | saucer = Just { hp = spec.hp, mode = State.Waking, timer = spec.ring.warn * 2, ring = 0, flash = 0, lanes = [] }
                    , lock = Just s.camY
                  }
                , [ TrainHorn ]
                )

            else
                quiet s

        ( Just spec, Just sc0 ) ->
            let
                sc =
                    { sc0 | flash = max 0 (sc0.flash - 1), timer = sc0.timer - 1 }

                set sc2 =
                    { s | saucer = Just sc2 }

                centre =
                    { x = spec.x, y = spec.y }
            in
            if sc.hp <= 0 && sc.mode /= State.Downed then
                ( { s | saucer = Just { sc | mode = State.Downed, hp = 0 }, bossDone = True, bullets = [], aliens = [] }
                , [ BossStunned centre ]
                )

            else if sc.timer > 0 then
                quiet (set sc)

            else
                case sc.mode of
                    State.Waking ->
                        quiet (set { sc | mode = State.Ringing, timer = spec.ring.warn + 10, ring = 0 })

                    State.Ringing ->
                        let
                            bullets =
                                gappedRing s { x = spec.x, y = spec.y + spec.h / 2 } spec.ring spec.gap sc.ring |> List.take (s.content.stage.bulletCap - List.length s.bullets)

                            ring =
                                sc.ring + 1

                            ( lanes, rng ) =
                                pickLanes spec s.rng
                        in
                        ( { s
                            | bullets = s.bullets ++ bullets
                            , rng = rng
                            , saucer =
                                Just
                                    (if ring >= spec.rings then
                                        { sc | mode = State.Lanes, timer = spec.trolleyWarn, ring = 0, lanes = lanes }

                                     else
                                        { sc | timer = spec.ring.every, ring = ring }
                                    )
                          }
                        , [ AlienShot { centre | y = centre.y + spec.h / 2 } ]
                        )

                    State.Lanes ->
                        let
                            ( trolleys, nextId ) =
                                List.foldl
                                    (\x ( acc, id ) ->
                                        ( { id = id
                                          , kind = Trolley
                                          , pos = { x = x, y = laneTop spec }
                                          , home = { x = x, y = laneTop spec }
                                          , hp = s.content.aliens.trolley.hp
                                          , fireIn = 0
                                          , every = 0
                                          , bulletSpeed = Nothing
                                          , harmless = False
                                          , wave = -1
                                          , age = s.content.aliens.beamSteps
                                          , flash = 0
                                          , dir = 0
                                          , revealed = True
                                          , volleys = 0
                                          }
                                            :: acc
                                        , id + 1
                                        )
                                    )
                                    ( [], s.nextId )
                                    sc.lanes
                        in
                        ( { s | aliens = s.aliens ++ trolleys, nextId = nextId, saucer = Just { sc | mode = State.Resting, timer = spec.trolleyEvery, lanes = [] } }
                        , [ TrainHorn ]
                        )

                    State.Resting ->
                        quiet (set { sc | mode = State.Ringing, timer = spec.ring.warn + 10 })

                    State.Downed ->
                        quiet s


{-| Where the saucer's trolleys start: just below the roof edge.
-}
laneTop : Content.SaucerSpec -> Float
laneTop spec =
    spec.y + spec.h / 2 + 34


pickLanes : Content.SaucerSpec -> Int -> ( List Float, Int )
pickLanes spec rng0 =
    List.foldl
        (\_ ( picked, ( left, g ) ) ->
            let
                ( f, g2 ) =
                    Rng.float g

                i =
                    min (List.length left - 1) (floor (f * toFloat (List.length left)))
            in
            case List.drop i left of
                x :: _ ->
                    ( x :: picked, ( List.take i left ++ List.drop (i + 1) left, g2 ) )

                [] ->
                    ( picked, ( left, g2 ) )
        )
        ( [], ( spec.lanes, rng0 ) )
        (List.range 1 spec.trolleyCount)
        |> (\( picked, ( _, g ) ) -> ( picked, g ))


{-| A ring with a gap. Each ring of a volley turns the gap a little further from him,
so he has to move to find it.
-}
gappedRing : GameState -> Vec -> Content.Fire -> Int -> Int -> List Bullet
gappedRing s from f gap ring =
    let
        gapAt =
            Vec.angleOf (Vec.sub s.hero.pos from) + toFloat (modBy 3 ring - 1) * 28

        stepA =
            360 / toFloat f.count

        speed =
            f.speed * slowFactor s / 60

        angles =
            List.range 0 (f.count - 1)
                |> List.map (\i -> gapAt + stepA / 2 + toFloat i * stepA)
                |> List.sortBy (\a -> abs (Vec.angleDiff gapAt a))
                |> List.drop gap
    in
    if Vec.dist from s.hero.pos > 24 then
        List.map (\a -> { pos = from, vel = Vec.fromAngle a speed }) angles

    else
        []


activeSaucer : GameState -> Maybe Content.SaucerSpec
activeSaucer s =
    case ( s.content.stage.saucer, s.saucer ) of
        ( Just spec, Just sc ) ->
            if sc.mode == State.Waking || sc.mode == State.Downed then
                Nothing

            else
                Just spec

        _ ->
            Nothing


saucerBox : Content.SaucerSpec -> Box
saucerBox spec =
    { x = spec.x - spec.w / 2, y = spec.y - spec.h / 2, w = spec.w, h = spec.h }


{-| The box of the saucer or the teacher, while it can be hurt.
-}
otherBoss : GameState -> Maybe Box
otherBoss s =
    case activeSaucer s of
        Just spec ->
            Just (saucerBox spec)

        Nothing ->
            case ( s.content.stage.teacher, s.teacher ) of
                ( Just spec, Just t ) ->
                    if t.mode == State.Assembling || t.mode == State.Dismissed then
                        Nothing

                    else
                        Just { x = spec.x - spec.w / 2, y = spec.y - spec.h / 2, w = spec.w, h = spec.h }

                _ ->
                    case ( s.content.stage.mothership, s.mothership ) of
                        ( Just spec, Just m ) ->
                            if m.mode == State.Fighting then
                                Just (motherBox spec m)

                            else
                                Nothing

                        _ ->
                            Nothing



-- THE MOTHERSHIP OVER OUR PARENTS' HOUSE


{-| Where the mothership is: it comes down from above the roofs, then sweeps.
-}
motherBox : Content.MothershipSpec -> State.Mothership -> Box
motherBox spec m =
    let
        x =
            spec.x + spec.sweep * sin (2 * pi * toFloat m.age / spec.period)

        y =
            if m.mode == State.Descending then
                spec.y - toFloat m.timer * 0.5

            else
                spec.y
    in
    { x = x - spec.w / 2, y = y - spec.h / 2, w = spec.w, h = spec.h }


updateMothership : GameState -> Out
updateMothership s =
    case ( s.content.stage.mothership, s.mothership ) of
        ( Nothing, _ ) ->
            quiet s

        ( Just spec, Nothing ) ->
            if not s.bossDone && s.camY <= spec.at then
                ( { s
                    | mothership = Just { hp = spec.hp, mode = State.Descending, phase = 0, timer = 120, fanIn = 0, ringIn = 0, ring = 0, flash = 0, age = 0 }
                    , lock = Just s.camY
                  }
                , [ TrainHorn ]
                )

            else
                quiet s

        ( Just spec, Just m0 ) ->
            let
                moving =
                    m0.mode == State.Fighting || m0.mode == State.Pausing

                m =
                    { m0
                        | flash = max 0 (m0.flash - 1)
                        , timer = max 0 (m0.timer - 1)
                        , age =
                            if moving then
                                m0.age + 1

                            else
                                m0.age
                    }

                box =
                    motherBox spec m

                from =
                    { x = box.x + box.w / 2, y = box.y + box.h - 2 }

                phaseNow =
                    if m.hp > spec.hp * 2 / 3 then
                        0

                    else if m.hp > spec.hp / 3 then
                        1

                    else
                        2

                slow k =
                    if m.phase == 2 then
                        round (toFloat k * spec.bothSlow)

                    else
                        k

                room n =
                    List.take (s.content.stage.bulletCap - List.length s.bullets - n)

                fresh =
                    { m | mode = State.Fighting, fanIn = slow spec.fan.every // 2, ringIn = slow spec.ring.every }
            in
            if m.hp <= 0 && m.mode /= State.Fleeing then
                ( { s | mothership = Just { m | mode = State.Fleeing, hp = 0 }, bossDone = True, bullets = [], aliens = [] }
                , [ BossStunned from ]
                )

            else
                case m.mode of
                    State.Descending ->
                        if s.camY > spec.at then
                            -- back after a knockout: wait until he is here again
                            quiet { s | mothership = Just m0 }

                        else if m.timer == 0 then
                            quiet { s | mothership = Just fresh, lock = Just (Maybe.withDefault s.camY s.lock) }

                        else
                            quiet { s | mothership = Just m, lock = Just (Maybe.withDefault s.camY s.lock) }

                    State.Pausing ->
                        if m.timer == 0 then
                            quiet { s | mothership = Just fresh }

                        else
                            quiet { s | mothership = Just m }

                    State.Fleeing ->
                        quiet s

                    State.Fighting ->
                        if phaseNow > m.phase then
                            -- bullets clear between phases
                            ( { s | bullets = [], mothership = Just { m | mode = State.Pausing, phase = phaseNow, timer = spec.pause } }
                            , [ BossStunned from ]
                            )

                        else
                            let
                                fans =
                                    m.phase /= 1

                                rings =
                                    m.phase /= 0

                                fanNow =
                                    fans && m.fanIn <= 1

                                ringNow =
                                    rings && m.ringIn <= 1

                                aim =
                                    Vec.angleOf (Vec.sub s.hero.pos from)

                                speed f =
                                    f.speed * slowFactor s / 60

                                fanBullets =
                                    if fanNow && Vec.dist from s.hero.pos > 24 then
                                        List.range 0 (spec.fan.count - 1)
                                            |> List.map (\i -> { pos = from, vel = Vec.fromAngle (aim + (toFloat i - toFloat (spec.fan.count - 1) / 2) * spec.fan.spread) (speed spec.fan) })
                                            |> room 0

                                    else
                                        []

                                ringBullets =
                                    if ringNow then
                                        gappedRing s from spec.ring spec.gap m.ring |> room (List.length fanBullets)

                                    else
                                        []

                                m2 =
                                    { m
                                        | fanIn =
                                            if fanNow then
                                                slow spec.fan.every

                                            else if fans then
                                                m.fanIn - 1

                                            else
                                                m.fanIn
                                        , ringIn =
                                            if ringNow then
                                                slow spec.ring.every

                                            else if rings then
                                                m.ringIn - 1

                                            else
                                                m.ringIn
                                        , ring =
                                            if ringNow then
                                                m.ring + 1

                                            else
                                                m.ring
                                    }
                            in
                            ( { s | bullets = s.bullets ++ fanBullets ++ ringBullets, mothership = Just m2 }
                            , if fanNow || ringNow then
                                [ AlienShot from ]

                              else
                                []
                            )



-- THE TEACHER IN THE SCHOOL YARD


updateTeacher : GameState -> Out
updateTeacher s =
    case ( s.content.stage.teacher, s.teacher ) of
        ( Nothing, _ ) ->
            quiet s

        ( Just spec, Nothing ) ->
            if not s.bossDone && s.camY <= spec.at then
                let
                    rules =
                        s.content.aliens.pupil

                    pupils =
                        List.indexedMap
                            (\i p ->
                                { id = s.nextId + i
                                , kind = Pupil
                                , pos = p
                                , home = p
                                , hp = rules.hp
                                , fireIn = 100000
                                , every = 100000
                                , bulletSpeed = Nothing
                                , harmless = False
                                , wave = -1
                                , age = 0
                                , flash = 0
                                , dir = 1
                                , revealed = True
                                , volleys = 0
                                }
                            )
                            spec.pupils
                in
                ( { s
                    | teacher = Just { hp = spec.hp, mode = State.Assembling, timer = s.content.aliens.beamSteps + 40, next = 0, flash = 0 }
                    , aliens = s.aliens ++ pupils
                    , nextId = s.nextId + List.length pupils
                    , lock = Just s.camY
                  }
                , TrainHorn :: List.map (\p -> Beamed p.pos) pupils
                )

            else
                quiet s

        ( Just spec, Just t0 ) ->
            let
                t =
                    { t0 | flash = max 0 (t0.flash - 1), timer = t0.timer - 1 }

                set t2 =
                    { s | teacher = Just t2 }

                centre =
                    { x = spec.x, y = spec.y }

                pupils =
                    List.filter (\a -> a.kind == Pupil) s.aliens |> List.sortBy .id

                -- she calls the roll faster as she tires
                gap =
                    round (toFloat spec.rollGap * (0.6 + 0.4 * max 0 t.hp / spec.hp))
            in
            if t.hp <= 0 && t.mode /= State.Dismissed then
                ( { s | teacher = Just { t | mode = State.Dismissed, hp = 0 }, bossDone = True, bullets = [], aliens = [] }
                , [ BossStunned centre ]
                )

            else if t.timer > 0 then
                quiet (set t)

            else
                case t.mode of
                    State.Assembling ->
                        quiet (set { t | mode = State.Calling, timer = gap, next = 0 })

                    State.Calling ->
                        case List.drop t.next pupils of
                            pupil :: _ ->
                                let
                                    warn =
                                        s.content.aliens.pupil.fire |> Maybe.map .warn |> Maybe.withDefault 0
                                in
                                ( { s
                                    | teacher = Just { t | timer = gap, next = t.next + 1 }
                                    , aliens =
                                        List.map
                                            (\a ->
                                                if a.id == pupil.id then
                                                    { a | fireIn = warn + 1 }

                                                else
                                                    a
                                            )
                                            s.aliens
                                  }
                                , []
                                )

                            [] ->
                                quiet (set { t | mode = State.Chalk, timer = spec.chalk.warn, next = 0 })

                    State.Chalk ->
                        let
                            f =
                                spec.chalk

                            aim =
                                Vec.angleOf (Vec.sub s.hero.pos centre)

                            speed =
                                f.speed * slowFactor s / 60

                            bullets =
                                if Vec.dist centre s.hero.pos > 24 then
                                    List.range 0 (f.count - 1)
                                        |> List.map (\i -> { pos = centre, vel = Vec.fromAngle (aim + (toFloat i - toFloat (f.count - 1) / 2) * f.spread) speed })
                                        |> List.take (s.content.stage.bulletCap - List.length s.bullets)

                                else
                                    []
                        in
                        ( { s | bullets = s.bullets ++ bullets, teacher = Just { t | mode = State.Calling, timer = gap * 2 } }
                        , [ AlienShot centre ]
                        )

                    State.Dismissed ->
                        quiet s
