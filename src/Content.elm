module Content exposing
    ( AlienKind(..)
    , AlienRules
    , Aliens
    , BossSpec
    , Checkpoint
    , Content
    , Credits
    , Ending
    , Fire
    , Gun
    , Helpers
    , HeroRules
    , Inside
    , MothershipSpec
    , Outside
    , Pattern(..)
    , Point
    , Rescue
    , SaucerSpec
    , ShotSpec
    , Solid
    , Spawn
    , Stage
    , TeacherSpec
    , Trigger(..)
    , Wave
    , decoder
    , rulesFor
    )

{-| Every tunable number, decoded from content/\*.json at start-up. Times are in
steps (60 a second), speeds in pixels a second, angles in degrees.
-}

import Json.Decode as D exposing (Decoder)


type alias Content =
    { hero : HeroRules
    , aliens : Aliens
    , stage : Stage
    , stages : List Stage
    , ending : Ending
    }


{-| The ending: outside our parents' house, inside at the cake, then the credits.
Places are in pixels on the 192 x 400 scene, feet positions for people.
-}
type alias Ending =
    { outside : Outside
    , inside : Inside
    , credits : Credits
    }


type alias Point =
    { x : Float, y : Float }


type alias Outside =
    { doorOpens : Int
    , stepOut : Int
    , stepSteps : Int
    , shoutAt : Int
    , shoutFor : Int
    , wobbleAt : Int
    , leaveAt : Int
    , walkAt : Int
    , mothership : Point
    , start : Point
    , door : Point
    , doorRadius : Float
    , minY : Float
    , maxY : Float
    , edge : Float
    , wall : ( Float, Float )
    , gate : ( Float, Float )
    , autoAfter : Int
    , family : List ( String, Point )
    }


type alias Inside =
    { blowAt : Int
    , outAt : Int
    , creditsAt : Int
    , table : Point
    , cake : Point
    , family : List ( String, Point )
    }


type alias Credits =
    { speed : Float
    , hold : Int
    , lines : List ( Float, String )
    }


type alias HeroRules =
    { speed : Float
    , deadzone : Float
    , gentlePull : Float
    , backSpeed : Float
    , hitbox : Float
    , bodyW : Float
    , bodyH : Float
    , bodyDy : Float
    , safeSteps : Int
    , freezeSteps : Int
    , popRadius : Float
    , knockoutHits : Int
    , drinkRadius : Float
    , droppedLife : Int
    , droppedBlink : Int
    , shotSpeed : Float
    , aimBend : Float
    , aimCone : Float
    , homingTurn : Float
    , burstVolleys : Int
    , burstGap : Int
    , knockoutSteps : Int
    , guns : List Gun
    , helpers : Helpers
    }


{-| J's toy train sweeps the bullets in its path; A points at mimics within range.
-}
type alias Helpers =
    { trainEvery : Int
    , trainSpeed : Float
    , trainReach : Float
    , trainLength : Float
    , pointRange : Float
    }


type alias Gun =
    { name : String
    , interval : Int
    , pierce : Bool
    , homing : Bool
    , shots : List ShotSpec
    }


type alias ShotSpec =
    { angle : Float, offset : Float, damage : Float }


type AlienKind
    = Drone
    | Walker
    | Carrier
    | Turret
    | Trolley
    | Mimic
    | Pupil


type alias Aliens =
    { beamSteps : Int
    , quietAfter : Int
    , quietStep : Float
    , quietFloor : Float
    , drone : AlienRules
    , walker : AlienRules
    , carrier : AlienRules
    , turret : AlienRules
    , trolley : AlienRules
    , mimic : AlienRules
    , pupil : AlienRules
    }


type alias AlienRules =
    { hp : Float
    , w : Float
    , h : Float
    , speed : Float
    , drift : Float
    , driftPeriod : Float
    , fire : Maybe Fire
    , reveal : Float
    , burst : Int
    }


type Pattern
    = Aimed
    | Fan
    | Ring


type alias Fire =
    { pattern : Pattern
    , every : Int
    , warn : Int
    , count : Int
    , spread : Float
    , speed : Float
    }


type alias Stage =
    { name : String
    , length : Float
    , bulletCap : Int
    , follow : Float
    , checkpoints : List Checkpoint
    , solids : List Solid
    , bottles : List { x : Float, y : Float }
    , waves : List Wave
    , rescue : Rescue
    , boss : Maybe BossSpec
    , saucer : Maybe SaucerSpec
    , teacher : Maybe TeacherSpec
    , mothership : Maybe MothershipSpec
    }


type alias Checkpoint =
    { x : Float, y : Float }


{-| Something upright. A low solid stops him but lets bullets pass.
-}
type alias Solid =
    { kind : String, x : Float, y : Float, w : Float, h : Float, low : Bool }


type Trigger
    = At Float
    | After Int


type alias Wave =
    { trigger : Trigger
    , lock : Bool
    , aliens : List Spawn
    }


{-| Where an alien beams down, measured from the top of the screen at that moment.
-}
type alias Spawn =
    { kind : AlienKind
    , x : Float
    , y : Float
    , harmless : Bool
    , every : Maybe Int
    , bulletSpeed : Maybe Float
    }


type alias Rescue =
    { who : String, x : Float, y : Float, to : Float }


{-| The train: it warns, races past, then pulls in and fires fans from its doors.
It can only be hurt while it is in view.
-}
type alias BossSpec =
    { at : Float
    , trackY : Float
    , hp : Float
    , length : Float
    , height : Float
    , raceSpeed : Float
    , warnSteps : Int
    , stopSteps : Int
    , doors : List Float
    , fire : Fire
    , finisherSteps : Int
    }


{-| The saucer parked on the shops' roof: rings with a gap, then trolleys sent
rolling down lanes that flash first.
-}
type alias SaucerSpec =
    { at : Float
    , x : Float
    , y : Float
    , hp : Float
    , w : Float
    , h : Float
    , ring : Fire
    , gap : Int
    , rings : Int
    , trolleyEvery : Int
    , trolleyCount : Int
    , trolleyWarn : Int
    , lanes : List Float
    , finisherSteps : Int
    }


{-| The mothership over our parents' house, sweeping side to side. Each of the
three phases starts when its share of health is gone: fans, then rings with a
gap, then both at once, more slowly.
-}
type alias MothershipSpec =
    { at : Float
    , x : Float
    , y : Float
    , hp : Float
    , w : Float
    , h : Float
    , sweep : Float
    , period : Float
    , fan : Fire
    , ring : Fire
    , gap : Int
    , bothSlow : Float
    , pause : Int
    , finisherSteps : Int
    }


{-| The alien teacher in the school yard. She calls the roll and each pupil fires
in turn, then she throws a fan of chalk.
-}
type alias TeacherSpec =
    { at : Float
    , x : Float
    , y : Float
    , hp : Float
    , w : Float
    , h : Float
    , pupils : List Point
    , rollGap : Int
    , chalk : Fire
    , bell : Point
    , finisherSteps : Int
    }


rulesFor : AlienKind -> Aliens -> AlienRules
rulesFor kind aliens =
    case kind of
        Drone ->
            aliens.drone

        Walker ->
            aliens.walker

        Carrier ->
            aliens.carrier

        Turret ->
            aliens.turret

        Trolley ->
            aliens.trolley

        Mimic ->
            aliens.mimic

        Pupil ->
            aliens.pupil



-- DECODERS


andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap =
    D.map2 (|>)


field : String -> Decoder a -> Decoder (a -> b) -> Decoder b
field name d =
    andMap (D.field name d)


optional : String -> Decoder a -> a -> Decoder (a -> b) -> Decoder b
optional name d fallback =
    andMap (D.oneOf [ D.field name d, D.succeed fallback ])


decoder : Decoder Content
decoder =
    D.field "stages" (D.list stageDecoder)
        |> D.andThen
            (\stages ->
                case stages of
                    first :: _ ->
                        D.map3 (\hero aliens ending -> Content hero aliens first stages ending)
                            (D.field "hero" heroDecoder)
                            (D.field "aliens" aliensDecoder)
                            (D.field "ending" endingDecoder)

                    [] ->
                        D.fail "no stages"
            )


point : Decoder Point
point =
    D.map2 Point (D.index 0 D.float) (D.index 1 D.float)


pair : Decoder ( Float, Float )
pair =
    D.map2 Tuple.pair (D.index 0 D.float) (D.index 1 D.float)


endingDecoder : Decoder Ending
endingDecoder =
    D.map3 Ending
        (D.field "outside" outsideDecoder)
        (D.field "inside" insideDecoder)
        (D.field "credits" creditsDecoder)


outsideDecoder : Decoder Outside
outsideDecoder =
    D.succeed Outside
        |> field "doorOpens" D.int
        |> field "stepOut" D.int
        |> field "stepSteps" D.int
        |> field "shoutAt" D.int
        |> field "shoutFor" D.int
        |> field "wobbleAt" D.int
        |> field "leaveAt" D.int
        |> field "walkAt" D.int
        |> field "mothership" point
        |> field "start" point
        |> field "door" point
        |> field "doorRadius" D.float
        |> field "minY" D.float
        |> field "maxY" D.float
        |> field "edge" D.float
        |> field "wall" pair
        |> field "gate" pair
        |> field "autoAfter" D.int
        |> field "family" (D.keyValuePairs point)


insideDecoder : Decoder Inside
insideDecoder =
    D.succeed Inside
        |> field "blowAt" D.int
        |> field "outAt" D.int
        |> field "creditsAt" D.int
        |> field "table" point
        |> field "cake" point
        |> field "family" (D.keyValuePairs point)


creditsDecoder : Decoder Credits
creditsDecoder =
    D.map3 Credits
        (D.field "speed" D.float)
        (D.field "hold" D.int)
        (D.field "lines" (D.list (D.map2 Tuple.pair (D.index 0 D.float) (D.index 1 D.string))))


heroDecoder : Decoder HeroRules
heroDecoder =
    D.succeed HeroRules
        |> field "speed" D.float
        |> field "deadzone" D.float
        |> field "gentlePull" D.float
        |> field "backSpeed" D.float
        |> field "hitbox" D.float
        |> andMap (D.at [ "body", "w" ] D.float)
        |> andMap (D.at [ "body", "h" ] D.float)
        |> andMap (D.at [ "body", "dy" ] D.float)
        |> field "safeSteps" D.int
        |> field "freezeSteps" D.int
        |> field "popRadius" D.float
        |> field "knockoutHits" D.int
        |> field "drinkRadius" D.float
        |> field "droppedLife" D.int
        |> field "droppedBlink" D.int
        |> field "shotSpeed" D.float
        |> field "aimBend" D.float
        |> field "aimCone" D.float
        |> field "homingTurn" D.float
        |> field "burstVolleys" D.int
        |> field "burstGap" D.int
        |> field "knockoutSteps" D.int
        |> field "guns" (D.list gunDecoder)
        |> field "helpers"
            (D.map5 Helpers
                (D.field "trainEvery" D.int)
                (D.field "trainSpeed" D.float)
                (D.field "trainReach" D.float)
                (D.field "trainLength" D.float)
                (D.field "pointRange" D.float)
            )


gunDecoder : Decoder Gun
gunDecoder =
    D.map5 Gun
        (D.field "name" D.string)
        (D.field "interval" D.int)
        (D.field "pierce" D.bool)
        (D.field "homing" D.bool)
        (D.field "shots"
            (D.list
                (D.map3 ShotSpec
                    (D.field "angle" D.float)
                    (D.field "offset" D.float)
                    (D.field "damage" D.float)
                )
            )
        )


aliensDecoder : Decoder Aliens
aliensDecoder =
    D.succeed Aliens
        |> field "beamSteps" D.int
        |> andMap (D.at [ "quietHelp", "after" ] D.int)
        |> andMap (D.at [ "quietHelp", "step" ] D.float)
        |> andMap (D.at [ "quietHelp", "floor" ] D.float)
        |> field "drone" alienDecoder
        |> field "walker" alienDecoder
        |> field "carrier" alienDecoder
        |> field "turret" alienDecoder
        |> field "trolley" alienDecoder
        |> field "mimic" alienDecoder
        |> field "pupil" alienDecoder


alienDecoder : Decoder AlienRules
alienDecoder =
    D.succeed AlienRules
        |> field "hp" D.float
        |> field "w" D.float
        |> field "h" D.float
        |> field "speed" D.float
        |> field "drift" D.float
        |> field "driftPeriod" D.float
        |> field "fire" (D.nullable fireDecoder)
        |> optional "reveal" D.float 0
        |> optional "burst" D.int 0


fireDecoder : Decoder Fire
fireDecoder =
    D.map6 Fire
        (D.field "pattern" patternDecoder)
        (D.field "every" D.int)
        (D.field "warn" D.int)
        (D.field "count" D.int)
        (D.field "spread" D.float)
        (D.field "speed" D.float)


patternDecoder : Decoder Pattern
patternDecoder =
    D.string
        |> D.andThen
            (\s ->
                case s of
                    "aimed" ->
                        D.succeed Aimed

                    "fan" ->
                        D.succeed Fan

                    "ring" ->
                        D.succeed Ring

                    _ ->
                        D.fail ("unknown pattern " ++ s)
            )


kindDecoder : Decoder AlienKind
kindDecoder =
    D.string
        |> D.andThen
            (\s ->
                case s of
                    "drone" ->
                        D.succeed Drone

                    "walker" ->
                        D.succeed Walker

                    "carrier" ->
                        D.succeed Carrier

                    "turret" ->
                        D.succeed Turret

                    "trolley" ->
                        D.succeed Trolley

                    "mimic" ->
                        D.succeed Mimic

                    "pupil" ->
                        D.succeed Pupil

                    _ ->
                        D.fail ("unknown alien " ++ s)
            )


stageDecoder : Decoder Stage
stageDecoder =
    D.succeed Stage
        |> field "name" D.string
        |> field "length" D.float
        |> field "bulletCap" D.int
        |> field "follow" D.float
        |> field "checkpoints" (D.list (D.map2 Checkpoint (D.field "x" D.float) (D.field "y" D.float)))
        |> field "solids" (D.list solidDecoder)
        |> field "bottles" (D.list (D.map2 (\x y -> { x = x, y = y }) (D.field "x" D.float) (D.field "y" D.float)))
        |> field "waves" (D.list waveDecoder)
        |> field "rescue"
            (D.map4 Rescue
                (D.field "who" D.string)
                (D.field "x" D.float)
                (D.field "y" D.float)
                (D.field "to" D.float)
            )
        |> optional "boss" (D.map Just bossDecoder) Nothing
        |> optional "saucer" (D.map Just saucerDecoder) Nothing
        |> optional "teacher" (D.map Just teacherDecoder) Nothing
        |> optional "mothership" (D.map Just mothershipDecoder) Nothing


mothershipDecoder : Decoder MothershipSpec
mothershipDecoder =
    D.succeed MothershipSpec
        |> field "at" D.float
        |> field "x" D.float
        |> field "y" D.float
        |> field "hp" D.float
        |> field "w" D.float
        |> field "h" D.float
        |> field "sweep" D.float
        |> field "period" D.float
        |> field "fan" fireDecoder
        |> field "ring" fireDecoder
        |> field "gap" D.int
        |> field "bothSlow" D.float
        |> field "pause" D.int
        |> field "finisherSteps" D.int


teacherDecoder : Decoder TeacherSpec
teacherDecoder =
    D.succeed TeacherSpec
        |> field "at" D.float
        |> field "x" D.float
        |> field "y" D.float
        |> field "hp" D.float
        |> field "w" D.float
        |> field "h" D.float
        |> field "pupils" (D.list point)
        |> field "rollGap" D.int
        |> field "chalk" fireDecoder
        |> field "bell" point
        |> field "finisherSteps" D.int


saucerDecoder : Decoder SaucerSpec
saucerDecoder =
    D.succeed SaucerSpec
        |> field "at" D.float
        |> field "x" D.float
        |> field "y" D.float
        |> field "hp" D.float
        |> field "w" D.float
        |> field "h" D.float
        |> field "ring" fireDecoder
        |> field "gap" D.int
        |> field "rings" D.int
        |> andMap (D.at [ "trolleys", "every" ] D.int)
        |> andMap (D.at [ "trolleys", "count" ] D.int)
        |> andMap (D.at [ "trolleys", "warn" ] D.int)
        |> andMap (D.at [ "trolleys", "lanes" ] (D.list D.float))
        |> field "finisherSteps" D.int


bossDecoder : Decoder BossSpec
bossDecoder =
    D.succeed BossSpec
        |> field "at" D.float
        |> field "trackY" D.float
        |> field "hp" D.float
        |> field "length" D.float
        |> field "height" D.float
        |> field "raceSpeed" D.float
        |> field "warnSteps" D.int
        |> field "stopSteps" D.int
        |> field "doors" (D.list D.float)
        |> field "fire" fireDecoder
        |> field "finisherSteps" D.int


solidDecoder : Decoder Solid
solidDecoder =
    D.succeed Solid
        |> field "kind" D.string
        |> field "x" D.float
        |> field "y" D.float
        |> field "w" D.float
        |> field "h" D.float
        |> optional "low" D.bool False


waveDecoder : Decoder Wave
waveDecoder =
    D.map3 Wave
        (D.oneOf
            [ D.field "at" D.float |> D.map At
            , D.field "after" D.int |> D.map After
            ]
        )
        (D.field "lock" D.bool)
        (D.field "aliens" (D.list spawnDecoder))


spawnDecoder : Decoder Spawn
spawnDecoder =
    D.succeed Spawn
        |> field "kind" kindDecoder
        |> field "x" D.float
        |> field "y" D.float
        |> optional "harmless" D.bool False
        |> optional "every" (D.map Just D.int) Nothing
        |> optional "bulletSpeed" (D.map Just D.float) Nothing
