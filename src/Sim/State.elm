module Sim.State exposing
    ( Alien
    , Boss
    , BossMode(..)
    , Bullet
    , Debug
    , Dropped
    , GameEvent(..)
    , GameState
    , Hero
    , MotherMode(..)
    , Mothership
    , Phase(..)
    , Saucer
    , SaucerMode(..)
    , Saved
    , Shot
    , Stats
    , Teacher
    , TeacherMode(..)
    , bossFight
    , gun
    , helper
    , new
    , nextStage
    , placedBottles
    , viewH
    , viewW
    )

import Array exposing (Array)
import Content exposing (AlienKind, Content, Gun)
import Dict exposing (Dict)
import Set exposing (Set)
import Sim.Rng as Rng
import Sim.Vec exposing (Vec)


viewW : Float
viewW =
    192


viewH : Float
viewH =
    400


type alias GameState =
    { content : Content
    , rng : Int
    , tick : Int
    , hero : Hero
    , shots : List Shot
    , bullets : List Bullet
    , aliens : List Alien
    , dropped : List Dropped
    , drunk : Set Int
    , fired : Set Int
    , cleared : Set Int
    , camY : Float
    , lock : Maybe Float
    , freeze : Int
    , knockout : Int
    , checkpoint : Saved
    , koCounts : Dict Int Int
    , phase : Phase
    , stats : Stats
    , nextId : Int
    , debug : Debug
    , boss : Maybe Boss
    , bossDone : Bool
    , stageIndex : Int
    , saucer : Maybe Saucer
    , teacher : Maybe Teacher
    , mothership : Maybe Mothership
    , toyTrain : Maybe Vec
    , trainIn : Int
    , saved : Bool
    }


{-| The mothership. phase counts from 0; age drives its sweep.
-}
type alias Mothership =
    { hp : Float
    , mode : MotherMode
    , phase : Int
    , timer : Int
    , fanIn : Int
    , ringIn : Int
    , ring : Int
    , flash : Int
    , age : Int
    }


type MotherMode
    = Descending
    | Fighting
    | Pausing
    | Fleeing


{-| The teacher. next is the pupil whose name she calls next.
-}
type alias Teacher =
    { hp : Float
    , mode : TeacherMode
    , timer : Int
    , next : Int
    , flash : Int
    }


type TeacherMode
    = Assembling
    | Calling
    | Chalk
    | Dismissed


{-| The rooftop saucer. lanes are where the next trolleys will roll.
-}
type alias Saucer =
    { hp : Float
    , mode : SaucerMode
    , timer : Int
    , ring : Int
    , flash : Int
    , lanes : List Float
    }


type SaucerMode
    = Waking
    | Ringing
    | Lanes
    | Resting
    | Downed


{-| What a knockout goes back to: the checkpoint, and the bottles drunk before it.
-}
type alias Saved =
    { index : Int, drunk : Set Int }


type Phase
    = Playing
    | Rescue Vec
    | Freed Int
    | Cleared


type alias Boss =
    { hp : Float
    , x : Float
    , mode : BossMode
    , timer : Int
    , fireIn : Int
    , flash : Int
    }


{-| Warning says what comes next: a race past, or pulling in to stop.
-}
type BossMode
    = Warning BossMode
    | Racing
    | Arriving
    | Stopped
    | Leaving
    | Stunned


type alias Hero =
    { pos : Vec
    , hits : Int
    , safeFor : Int
    , cooldown : Int
    , facing : Int
    , burst : Int
    , moving : Bool
    , walk : Int
    }


type alias Shot =
    { pos : Vec
    , vel : Vec
    , damage : Float
    , pierce : Bool
    , homing : Bool
    , hit : List Int
    , level : Int
    }


type alias Bullet =
    { pos : Vec, vel : Vec }


type alias Alien =
    { id : Int
    , kind : AlienKind
    , pos : Vec
    , home : Vec
    , hp : Float
    , fireIn : Int
    , every : Int
    , bulletSpeed : Maybe Float
    , harmless : Bool
    , wave : Int
    , age : Int
    , flash : Int
    , dir : Float
    , revealed : Bool
    , volleys : Int
    }


type alias Dropped =
    { pos : Vec, life : Int }


type alias Stats =
    { steps : Int
    , levelSteps : Array Int
    , knockouts : Int
    , drinks : Int
    }


type alias Debug =
    { aimHelp : Bool, stepBack : Bool, invincible : Bool }


type GameEvent
    = Fired Int
    | HeroHit Int Vec
    | KnockedOut Vec
    | Respawned
    | BottleDrunk Vec
    | AlienDown AlienKind Vec
    | AlienHurt Vec
    | Clink Vec
    | AlienShot Vec
    | BulletsPopped (List Vec)
    | BottleDropped Vec
    | Beamed Vec
    | Freeing Vec
    | StageCleared
    | TrainHorn
    | BossStunned Vec
    | Whistle
    | MimicWoke Vec
    | SavedByC Vec


new : Content -> Int -> GameState
new content seed =
    let
        start =
            content.stage.checkpoints |> List.head |> Maybe.withDefault { x = 96, y = content.stage.length - 80 }
    in
    { content = content
    , rng = Rng.fromSeed seed
    , tick = 0
    , hero = { pos = start, hits = 0, safeFor = 0, cooldown = 0, facing = 6, burst = 0, moving = False, walk = 0 }
    , shots = []
    , bullets = []
    , aliens = []
    , dropped = []
    , drunk = Set.empty
    , fired = Set.empty
    , cleared = Set.empty
    , camY = content.stage.length - viewH
    , lock = Nothing
    , freeze = 0
    , knockout = 0
    , checkpoint = { index = 0, drunk = Set.empty }
    , koCounts = Dict.empty
    , phase = Playing
    , stats = { steps = 0, levelSteps = Array.repeat 5 0, knockouts = 0, drinks = 0 }
    , nextId = 1
    , debug = { aimHelp = True, stepBack = True, invincible = False }
    , boss = Nothing
    , bossDone = False
    , stageIndex = 0
    , saucer = Nothing
    , teacher = Nothing
    , mothership = Nothing
    , toyTrain = Nothing
    , trainIn = content.hero.helpers.trainEvery
    , saved = False
    }


{-| The next stage, if there is one: he keeps his goo, and the numbers carry on.
-}
nextStage : GameState -> Maybe GameState
nextStage s =
    List.drop (s.stageIndex + 1) s.content.stages
        |> List.head
        |> Maybe.map
            (\stage ->
                let
                    fresh =
                        new { content | stage = stage } 0

                    content =
                        s.content

                    h =
                        fresh.hero
                in
                { fresh
                    | rng = s.rng
                    , stats = s.stats
                    , debug = s.debug
                    , nextId = s.nextId
                    , stageIndex = s.stageIndex + 1
                    , hero = { h | hits = s.hero.hits }
                }
            )


{-| A boss fight is on: the boss has arrived and isn't beaten yet.
-}
bossFight : GameState -> Bool
bossFight s =
    not s.bossDone && (s.boss /= Nothing || s.saucer /= Nothing || s.teacher /= Nothing || s.mothership /= Nothing)


{-| Who walks with him: whoever was freed in the stage before.
-}
helper : GameState -> String
helper s =
    case s.stageIndex of
        1 ->
            "J"

        2 ->
            "C"

        3 ->
            "A"

        _ ->
            ""


gun : GameState -> Gun
gun state =
    state.content.hero.guns
        |> List.drop state.hero.hits
        |> List.head
        |> Maybe.withDefault { name = "", interval = 12, pierce = False, homing = False, shots = [] }


{-| Placed bottles still lying where they were left, with their numbers.
-}
placedBottles : GameState -> List ( Int, Vec )
placedBottles state =
    state.content.stage.bottles
        |> List.indexedMap Tuple.pair
        |> List.filter (\( i, _ ) -> not (Set.member i state.drunk))
