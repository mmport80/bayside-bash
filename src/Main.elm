module Main exposing (main)

{-| The shell around the rules: the fixed-rate loop, touch and keyboard input, the
title, pause and results screens, and the debug keys. The rules live in Sim.
-}

import Array
import Browser
import Browser.Events as Events
import Canvas
import Canvas.Texture exposing (Texture)
import Content exposing (Content)
import Ending exposing (Ending)
import Fx exposing (Fx)
import Html exposing (Html, div, text)
import Html.Attributes exposing (style)
import Html.Events
import Json.Decode as D
import Json.Encode as E
import Ports
import Render.Ending as RenderEnding
import Render.Scene as Scene exposing (Overlay(..))
import Render.Sprites as Sprites exposing (Sprites)
import Set exposing (Set)
import Sim.State as State exposing (GameEvent(..), GameState, viewH, viewW)
import Sim.Step as Step
import Sim.Stress as Stress
import Sim.Vec as Vec exposing (Vec)
import Sound


type alias Flags =
    { content : D.Value
    , seed : Int
    , width : Int
    , height : Int
    , dpr : Float
    , debugKeys : Bool
    , stress : Bool
    , aimHelp : Bool
    , stepBack : Bool
    , shake : Bool
    , music : Bool
    , sounds : Bool
    , savedStage : Int
    }


type Model
    = Failed String
    | Running Game


type Screen
    = TitleScreen
    | Playing
    | PausedScreen
    | EndingScreen Ending
    | Done


type alias Pointer =
    { id : Int, origin : Vec, current : Vec }


type alias Game =
    { content : Content
    , flags : Flags
    , state : GameState
    , fx : Fx
    , sprites : Sprites
    , screen : Screen
    , acc : Float
    , width : Int
    , height : Int
    , pointer : Maybe Pointer
    , keys : Set String
    , hitboxes : Bool
    , slow : Bool
    , note : Maybe ( String, Int )
    , seed : Int
    , perf : List Float
    , perfTime : Float
    , perfResult : Maybe String
    , music : Bool
    , sounds : Bool
    , savedStage : Int
    }


type Msg
    = Frame Float
    | Resized Int Int
    | Visibility Events.Visibility
    | PointerDown Int Float Float
    | PointerMove Int Float Float
    | PointerUp Int
    | KeyDown String
    | KeyUp String
    | SpriteLoaded Sprites.Sheet (Maybe Texture)


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }


init : Flags -> ( Model, Cmd Msg )
init flags =
    case D.decodeValue Content.decoder flags.content of
        Err e ->
            ( Failed (D.errorToString e), Cmd.none )

        Ok content ->
            ( Running
                { content = content
                , flags = flags
                , state = fresh content flags flags.seed
                , fx = Fx.init flags.seed
                , sprites = Sprites.empty
                , screen =
                    if flags.stress then
                        Playing

                    else
                        TitleScreen
                , acc = 0
                , width = flags.width
                , height = flags.height
                , pointer = Nothing
                , keys = Set.empty
                , hitboxes = False
                , slow = False
                , note = Nothing
                , seed = flags.seed
                , perf = []
                , perfTime = 0
                , perfResult = Nothing
                , music = flags.music
                , sounds = flags.sounds
                , savedStage = flags.savedStage
                }
            , Sound.mix flags.music flags.sounds
            )


fresh : Content -> Flags -> Int -> GameState
fresh content flags seed =
    let
        s =
            if flags.stress then
                Stress.new content seed

            else
                State.new content seed

        d =
            s.debug
    in
    { s | debug = { d | aimHelp = flags.aimHelp, stepBack = flags.stepBack } }


stepMs : Float
stepMs =
    1000 / 60


{-| CSS pixels per game pixel: the biggest whole number of device pixels that fits.
-}
scaleOf : Game -> Float
scaleOf g =
    let
        k =
            floor (min (toFloat g.width * g.flags.dpr / viewW) (toFloat g.height * g.flags.dpr / viewH)) |> max 1
    in
    toFloat k / g.flags.dpr


toGame : Game -> Vec -> Vec
toGame g p =
    let
        k =
            scaleOf g
    in
    { x = (p.x - (toFloat g.width - viewW * k) / 2) / k
    , y = (p.y - (toFloat g.height - viewH * k) / 2) / k
    }


stickRadius : Float
stickRadius =
    24


input : Game -> Step.Input
input g =
    let
        held k =
            List.any (\name -> Set.member name g.keys) k

        kx =
            (if held [ "ArrowRight", "d", "D" ] then
                1

             else
                0
            )
                - (if held [ "ArrowLeft", "a", "A" ] then
                    1

                   else
                    0
                  )

        ky =
            (if held [ "ArrowDown", "s", "S" ] then
                1

             else
                0
            )
                - (if held [ "ArrowUp", "w", "W" ] then
                    1

                   else
                    0
                  )
    in
    if kx /= 0 || ky /= 0 then
        Vec.scale (1 / Vec.len { x = kx, y = ky }) { x = kx, y = ky }

    else
        case g.pointer of
            Just p ->
                Vec.scale (1 / stickRadius) (Vec.sub p.current p.origin)

            Nothing ->
                Step.still


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case model of
        Failed _ ->
            ( model, Cmd.none )

        Running g ->
            updateGame msg g |> Tuple.mapFirst Running


updateGame : Msg -> Game -> ( Game, Cmd Msg )
updateGame msg g =
    case msg of
        Frame dt ->
            frame dt (measure dt g)

        Resized w h ->
            ( { g | width = w, height = h }, Cmd.none )

        Visibility Events.Hidden ->
            ( { g
                | screen =
                    if g.screen == Playing && not g.flags.stress then
                        PausedScreen

                    else
                        g.screen
                , pointer = Nothing
                , keys = Set.empty
                , acc = 0
              }
            , Cmd.none
            )

        Visibility Events.Visible ->
            ( g, Cmd.none )

        PointerDown id x y ->
            pointerDown id { x = x, y = y } g

        PointerMove id x y ->
            case g.pointer of
                Just p ->
                    if p.id == id then
                        let
                            cur =
                                { x = x, y = y }

                            d =
                                Vec.sub cur p.origin

                            l =
                                Vec.len d

                            origin =
                                if l > stickRadius then
                                    Vec.sub cur (Vec.scale (stickRadius / l) d)

                                else
                                    p.origin
                        in
                        ( { g | pointer = Just { p | current = cur, origin = origin } }, Cmd.none )

                    else
                        ( g, Cmd.none )

                Nothing ->
                    ( g, Cmd.none )

        PointerUp id ->
            if Maybe.map .id g.pointer == Just id then
                ( { g | pointer = Nothing }, Cmd.none )

            else
                ( g, Cmd.none )

        KeyDown key ->
            keyDown key { g | keys = Set.insert key g.keys }

        KeyUp key ->
            ( { g | keys = Set.remove key g.keys }, Cmd.none )

        SpriteLoaded sheet tex ->
            ( { g | sprites = Sprites.loaded sheet tex g.sprites }, Cmd.none )


pointerDown : Int -> Vec -> Game -> ( Game, Cmd Msg )
pointerDown id p g =
    case g.screen of
        TitleScreen ->
            let
                gp =
                    toGame g p
            in
            if g.savedStage > 0 && gp.y > Scene.startAgainY - 12 && gp.y < Scene.startAgainY + 12 then
                begin 0 g

            else
                begin g.savedStage g

        PausedScreen ->
            let
                gp =
                    toGame g p
            in
            if abs (gp.y - Scene.musicY) < 12 then
                settings { g | music = not g.music }

            else if abs (gp.y - Scene.soundY) < 12 then
                settings { g | sounds = not g.sounds }

            else
                ( { g | screen = Playing }, Sound.music g.state.hero.hits )

        Done ->
            restart g

        EndingScreen e ->
            if e.phase == Ending.Credits then
                ( { g | screen = EndingScreen (Ending.skip e) }, Cmd.none )

            else
                ( { g | pointer = Just { id = id, origin = p, current = p } }, Cmd.none )

        Playing ->
            let
                gp =
                    toGame g p
            in
            if gp.x > 166 && gp.y < 20 then
                ( { g | screen = PausedScreen, pointer = Nothing }, Sound.music -1 )

            else if g.pointer == Nothing then
                ( { g | pointer = Just { id = id, origin = p, current = p } }, Cmd.none )

            else
                ( g, Cmd.none )


{-| Start playing at a stage: 0 for the beginning, or the stage he had reached.
-}
begin : Int -> Game -> ( Game, Cmd Msg )
begin stage g =
    let
        go s =
            if s.stageIndex >= stage then
                s

            else
                State.nextStage s |> Maybe.map go |> Maybe.withDefault s

        state =
            go g.state
    in
    ( { g | screen = Playing, state = state, savedStage = state.stageIndex }
    , Cmd.batch [ Sound.unlocked, Sound.song (songFor state), Sound.music 0, save { g | savedStage = state.stageIndex } ]
    )


settings : Game -> ( Game, Cmd Msg )
settings g =
    ( g, Cmd.batch [ Sound.mix g.music g.sounds, save g ] )


save : Game -> Cmd Msg
save g =
    Ports.save (E.object [ ( "music", E.bool g.music ), ( "sounds", E.bool g.sounds ), ( "stage", E.int g.savedStage ) ])


{-| Each stage has its own tune, and every boss fight shares one.
-}
songFor : GameState -> Int
songFor s =
    if State.bossFight s then
        4

    else
        s.stageIndex


restart : Game -> ( Game, Cmd Msg )
restart g =
    let
        seed =
            g.seed + 1
    in
    ( { g | state = fresh g.content g.flags seed, seed = seed, fx = Fx.init seed, screen = Playing, acc = 0, pointer = Nothing }
    , Cmd.batch [ Sound.song 0, Sound.music 0 ]
    )


keyDown : String -> Game -> ( Game, Cmd Msg )
keyDown key g =
    let
        s =
            g.state

        d =
            s.debug

        h =
            s.hero

        noted text g2 =
            ( { g2 | note = Just ( text, 120 ) }, Cmd.none )

        onOff b =
            if b then
                "on"

            else
                "off"
    in
    case ( key, g.screen ) of
        ( "p", Playing ) ->
            ( { g | screen = PausedScreen }, Sound.music -1 )

        ( "Escape", Playing ) ->
            ( { g | screen = PausedScreen }, Sound.music -1 )

        ( _, TitleScreen ) ->
            if key == " " || key == "Enter" then
                begin g.savedStage g

            else if key == "n" then
                begin 0 g

            else
                ( g, Cmd.none )

        ( _, PausedScreen ) ->
            if List.member key [ "p", "Escape", " ", "Enter" ] then
                ( { g | screen = Playing }, Sound.music h.hits )

            else if key == "m" then
                settings { g | music = not g.music }

            else if key == "x" then
                settings { g | sounds = not g.sounds }

            else
                ( g, Cmd.none )

        ( _, Done ) ->
            if key == " " || key == "Enter" then
                restart g

            else
                ( g, Cmd.none )

        ( _, EndingScreen e ) ->
            if key == " " || key == "Enter" then
                ( { g | screen = EndingScreen (Ending.skip e) }, Cmd.none )

            else
                ( g, Cmd.none )

        ( _, Playing ) ->
            if not g.flags.debugKeys then
                ( g, Cmd.none )

            else
                case String.toInt key of
                    Just n ->
                        if n >= 0 && n <= 4 then
                            ( { g | state = { s | hero = { h | hits = n } } }, Sound.music n )

                        else
                            ( g, Cmd.none )

                    Nothing ->
                        case key of
                            "i" ->
                                noted ("Invincible " ++ onOff (not d.invincible)) { g | state = { s | debug = { d | invincible = not d.invincible } } }

                            "h" ->
                                noted ("Hitboxes " ++ onOff (not g.hitboxes)) { g | hitboxes = not g.hitboxes }

                            "m" ->
                                noted ("Slow motion " ++ onOff (not g.slow)) { g | slow = not g.slow }

                            "g" ->
                                noted ("Aim help " ++ onOff (not d.aimHelp)) { g | state = { s | debug = { d | aimHelp = not d.aimHelp } } }

                            "b" ->
                                noted ("Stepping back " ++ onOff (not d.stepBack)) { g | state = { s | debug = { d | stepBack = not d.stepBack } } }

                            "n" ->
                                noted "Next checkpoint" { g | state = jump s }

                            "e" ->
                                startEnding g

                            "s" ->
                                case State.nextStage s of
                                    Just next ->
                                        noted next.content.stage.name { g | state = next }

                                    Nothing ->
                                        ( g, Cmd.none )

                            _ ->
                                ( g, Cmd.none )


{-| Debug: move him and the camera to the next checkpoint.
-}
jump : GameState -> GameState
jump s =
    let
        next =
            s.checkpoint.index + 1

        stage =
            s.content.stage
    in
    case List.drop next stage.checkpoints |> List.head of
        Just cp ->
            let
                h =
                    s.hero

                camY =
                    max 0 (cp.y - stage.follow)

                passed =
                    stage.waves
                        |> List.indexedMap Tuple.pair
                        |> List.filterMap
                            (\( i, w ) ->
                                case w.trigger of
                                    Content.At y ->
                                        if y > camY then
                                            Just i

                                        else
                                            Nothing

                                    Content.After _ ->
                                        Nothing
                            )
                        |> Set.fromList

                passedAll =
                    stage.waves
                        |> List.indexedMap Tuple.pair
                        |> List.foldl
                            (\( i, w ) acc ->
                                case w.trigger of
                                    Content.After j ->
                                        if Set.member j acc then
                                            Set.insert i acc

                                        else
                                            acc

                                    Content.At _ ->
                                        acc
                            )
                            passed
            in
            { s
                | hero = { h | pos = cp }
                , camY = camY
                , checkpoint = { index = next, drunk = s.drunk }
                , aliens = []
                , bullets = []
                , shots = []
                , lock = Nothing
                , fired = passedAll
                , cleared = passedAll
            }

        Nothing ->
            s



-- THE LOOP


measure : Float -> Game -> Game
measure dt g =
    if not g.flags.stress || g.perfResult /= Nothing then
        g

    else
        let
            t =
                g.perfTime + dt

            frames =
                dt :: g.perf
        in
        if t >= 60000 then
            let
                n =
                    List.length frames

                onTime =
                    List.length (List.filter (\x -> x < 17.5) frames)

                sorted =
                    List.sort frames |> Array.fromList

                p95 =
                    Array.get (n * 95 // 100) sorted |> Maybe.withDefault 0

                share =
                    onTime * 100 // max 1 n
            in
            { g
                | perfTime = t
                , perf = []
                , perfResult =
                    Just
                        ((if share >= 95 then
                            "PASS "

                          else
                            "FAIL "
                         )
                            ++ String.fromInt share
                            ++ " on time, p95 "
                            ++ String.fromFloat (toFloat (round (p95 * 10)) / 10)
                            ++ " ms, "
                            ++ String.fromInt n
                            ++ " frames"
                        )
            }

        else
            { g | perfTime = t, perf = frames }


frame : Float -> Game -> ( Game, Cmd Msg )
frame dt g0 =
    let
        g =
            { g0
                | note =
                    g0.note
                        |> Maybe.andThen
                            (\( t, n ) ->
                                if n <= 1 then
                                    Nothing

                                else
                                    Just ( t, n - 1 )
                            )
            }
    in
    case g.screen of
        Playing ->
            playFrame dt g

        EndingScreen e ->
            endingFrame dt e g

        _ ->
            ( { g | acc = 0 }, Cmd.none )


{-| How many fixed steps this frame holds, and the time left over.
-}
steps : Float -> Game -> ( Int, Float )
steps dt g =
    let
        real =
            min dt 250

        acc =
            g.acc
                + (if g.slow then
                    real / 4

                   else
                    real
                  )

        n =
            min 4 (floor (acc / stepMs))
    in
    ( n
    , if n == 4 then
        0

      else
        acc - toFloat n * stepMs
    )


startEnding : Game -> ( Game, Cmd Msg )
startEnding g =
    let
        ( e, cues ) =
            Ending.init g.content g.state.hero.hits
    in
    ( { g | screen = EndingScreen e, pointer = Nothing, acc = 0, savedStage = 0 }, Cmd.batch [ Sound.ending cues, save { g | savedStage = 0 } ] )


endingFrame : Float -> Ending -> Game -> ( Game, Cmd Msg )
endingFrame dt e0 g =
    let
        ( n, leftover ) =
            steps dt g

        inp =
            input g

        ( e, cues ) =
            List.foldl
                (\_ ( e1, cs ) ->
                    let
                        ( e2, more ) =
                            Ending.step g.content inp e1
                    in
                    ( e2, cs ++ more )
                )
                ( e0, [] )
                (List.range 1 n)
    in
    ( { g
        | acc = leftover
        , screen =
            if e.phase == Ending.Over then
                Done

            else
                EndingScreen e
        , pointer =
            if e.phase /= e0.phase then
                Nothing

            else
                g.pointer
      }
    , Sound.ending cues
    )


playFrame : Float -> Game -> ( Game, Cmd Msg )
playFrame dt g =
    let
        ( n, leftover ) =
            steps dt g

        inp =
            input g

        ( state, fx, events ) =
            List.foldl
                (\_ ( s, f, evs ) ->
                    let
                        ( s2, more ) =
                            Step.step inp
                                (if g.flags.stress then
                                    Stress.topUp s

                                 else
                                    s
                                )
                    in
                    ( s2, Fx.tick (Fx.react more f), evs ++ more )
                )
                ( g.state, g.fx, [] )
                (List.range 1 n)

        cleared =
            List.member StageCleared events

        buzz =
            if List.any isKnockout events then
                Ports.vibrate 80

            else if List.any isHit events then
                Ports.vibrate 30

            else
                Cmd.none

        played =
            { g | state = state, fx = fx, acc = leftover }
    in
    if cleared then
        case State.nextStage state of
            Just next ->
                ( { played | state = next, note = Just ( next.content.stage.name, 180 ), savedStage = next.stageIndex }
                , Cmd.batch [ Sound.fromEvents events, Sound.song (songFor next), Sound.music next.hero.hits, save { played | savedStage = next.stageIndex } ]
                )

            Nothing ->
                startEnding played
                    |> Tuple.mapSecond (\c -> Cmd.batch [ Sound.fromEvents events, c ])

    else
        ( played
        , Cmd.batch
            [ Sound.fromEvents events
            , buzz
            , if songFor state /= songFor g.state then
                Sound.song (songFor state)

              else
                Cmd.none
            ]
        )


isHit : GameEvent -> Bool
isHit e =
    case e of
        HeroHit _ _ ->
            True

        _ ->
            False


isKnockout : GameEvent -> Bool
isKnockout e =
    case e of
        KnockedOut _ ->
            True

        _ ->
            False



-- VIEW


results : GameState -> List String
results s =
    let
        st =
            s.stats

        secs =
            st.steps // 60

        clock =
            String.fromInt (secs // 60) ++ ":" ++ String.padLeft 2 '0' (String.fromInt (modBy 60 secs))

        total =
            max 1 (List.sum (Array.toList st.levelSteps))

        share i =
            String.fromInt (Maybe.withDefault 0 (Array.get i st.levelSteps) * 100 // total)

        placed =
            List.length s.content.stage.bottles

        left =
            placed - Set.size s.drunk
    in
    [ s.content.stage.rescue.who ++ " is safe!"
    , ""
    , "Time " ++ clock
    , "Knockouts " ++ String.fromInt st.knockouts
    , "Drinks " ++ String.fromInt st.drinks
    , "Bottles left " ++ String.fromInt left ++ " of " ++ String.fromInt placed
    , ""
    , "Time at each gun, out of 100"
    , "0: " ++ share 0 ++ "  1: " ++ share 1 ++ "  2: " ++ share 2
    , "3: " ++ share 3 ++ "  4: " ++ share 4
    , ""
    , "Tap to play again"
    ]


view : Model -> Html Msg
view model =
    case model of
        Failed err ->
            div [ style "color" "#fff", style "padding" "1em", style "font" "12px monospace", style "white-space" "pre-wrap" ] [ text err ]

        Running g ->
            let
                k =
                    scaleOf g

                size n =
                    String.fromFloat (n * k) ++ "px"

                ui =
                    { stick =
                        g.pointer
                            |> Maybe.map
                                (\p ->
                                    ( toGame g p.origin, toGame g (Vec.add p.origin (clampLen stickRadius (Vec.sub p.current p.origin))) )
                                )
                    , stickRadius = stickRadius / k
                    , overlay =
                        case g.screen of
                            TitleScreen ->
                                Title
                                    (if g.savedStage > 0 then
                                        List.drop g.savedStage g.content.stages |> List.head |> Maybe.map .name

                                     else
                                        Nothing
                                    )

                            PausedScreen ->
                                Paused { music = g.music, sounds = g.sounds }

                            Done ->
                                Results (results g.state)

                            EndingScreen _ ->
                                NoOverlay

                            Playing ->
                                NoOverlay
                    , hitboxes = g.hitboxes
                    , shake = g.flags.shake
                    , perf =
                        if g.flags.stress then
                            Just
                                (Maybe.withDefault
                                    ("Bullet test " ++ String.fromInt (60 - round (g.perfTime / 1000)) ++ "s  " ++ String.fromInt (List.length g.state.bullets) ++ " b " ++ String.fromInt (List.length g.state.shots) ++ " s " ++ String.fromInt (List.length g.state.aliens) ++ " a")
                                    g.perfResult
                                )

                        else
                            Nothing
                    , note = Maybe.map Tuple.first g.note
                    }

                decodePointer tag =
                    D.map3 tag
                        (D.field "pointerId" D.int)
                        (D.field "clientX" D.float)
                        (D.field "clientY" D.float)
            in
            div
                [ style "position" "fixed"
                , style "inset" "0"
                , style "display" "flex"
                , style "align-items" "center"
                , style "justify-content" "center"
                , style "background" "#141220"
                , style "touch-action" "none"
                , Html.Events.on "pointerdown" (decodePointer PointerDown)
                , Html.Events.on "pointermove" (decodePointer PointerMove)
                , Html.Events.on "pointerup" (D.map PointerUp (D.field "pointerId" D.int))
                , Html.Events.on "pointercancel" (D.map PointerUp (D.field "pointerId" D.int))
                ]
                [ Canvas.toHtmlWith
                    { width = round viewW
                    , height = round viewH
                    , textures = Sprites.sources (List.length g.content.stages) SpriteLoaded
                    }
                    [ style "display" "block"
                    , style "width" (size viewW)
                    , style "height" (size viewH)
                    , style "image-rendering" "pixelated"
                    ]
                    (case g.screen of
                        EndingScreen e ->
                            RenderEnding.view g.content g.sprites e ++ Scene.stick ui

                        _ ->
                            Scene.view g.sprites g.fx ui g.state
                    )
                ]


clampLen : Float -> Vec -> Vec
clampLen r v =
    let
        l =
            Vec.len v
    in
    if l > r then
        Vec.scale (r / l) v

    else
        v


subscriptions : Model -> Sub Msg
subscriptions model =
    case model of
        Failed _ ->
            Sub.none

        Running _ ->
            Sub.batch
                [ Events.onAnimationFrameDelta Frame
                , Events.onResize Resized
                , Events.onVisibilityChange Visibility
                , Events.onKeyDown (D.map KeyDown (D.field "key" D.string))
                , Events.onKeyUp (D.map KeyUp (D.field "key" D.string))
                ]
