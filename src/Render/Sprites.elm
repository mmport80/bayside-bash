module Render.Sprites exposing (Sheet(..), Sprites, empty, loaded, sources, street)

{-| The generated sprite sheets in public/sprites (see art/gen/sprites.py). Until a
sheet has loaded, the scene draws plain shapes instead.

    hero.png     16 x 24 cells. Columns: down, down step, up, up step, left, left
                 step, right, right step. Rows: normal, white flash, goo 1 to 4,
                 then knocked out and cheer in row 6.
    aliens.png   24 x 24 cells. Rows: drone, walker, carrier (two frames, warning,
                 white), poof (four frames), items (bottle, bubble with J, J), turret pod,
                 trolley.
    street1.png  each stage's backdrop (street1.png, street2.png, ...), 192 px wide,
                 top of the stage at the top.
    boss.png     64 x 32 cells: engine, carriage, carriage with its doors open, the
                 rooftop saucer, the saucer warning;
                 the second row is the same in white.
    home.png     the ending: our parents' house at night, 192 x 400.
    room.png     the ending: the room with the cake, 192 x 400.
    ending.png   the family (16 x 24: dad, mum, C, A, each then cheering), cakes
                 (32 x 24 at y 24: lit, lit, blown out; the open door at x 96),
                 the mothership (96 x 40 at y 48, two frames) and the table front
                 (120 x 40 at y 88), then the mothership in white at y 128.
    school.png   the teacher, 48 x 48: standing, pointing, about to throw chalk; the
                 second row in white; then the bell, 16 x 16, two frames, at y 96.

-}

import Canvas.Texture as Texture exposing (Texture)
import Dict exposing (Dict)


type alias Sprites =
    { hero : Maybe Texture
    , aliens : Maybe Texture
    , streets : Dict Int Texture
    , boss : Maybe Texture
    , home : Maybe Texture
    , room : Maybe Texture
    , ending : Maybe Texture
    , school : Maybe Texture
    }


type Sheet
    = Hero
    | Aliens
    | Street Int
    | Boss
    | Home
    | Room
    | EndingSheet
    | School


empty : Sprites
empty =
    { hero = Nothing, aliens = Nothing, streets = Dict.empty, boss = Nothing, home = Nothing, room = Nothing, ending = Nothing, school = Nothing }


sources : Int -> (Sheet -> Maybe Texture -> msg) -> List (Texture.Source msg)
sources stages toMsg =
    [ Texture.loadFromImageUrl "sprites/hero.png" (toMsg Hero)
    , Texture.loadFromImageUrl "sprites/aliens.png" (toMsg Aliens)
    , Texture.loadFromImageUrl "sprites/boss.png" (toMsg Boss)
    , Texture.loadFromImageUrl "sprites/home.png" (toMsg Home)
    , Texture.loadFromImageUrl "sprites/room.png" (toMsg Room)
    , Texture.loadFromImageUrl "sprites/ending.png" (toMsg EndingSheet)
    , Texture.loadFromImageUrl "sprites/school.png" (toMsg School)
    ]
        ++ List.map (\i -> Texture.loadFromImageUrl ("sprites/street" ++ String.fromInt (i + 1) ++ ".png") (toMsg (Street i))) (List.range 0 (stages - 1))


loaded : Sheet -> Maybe Texture -> Sprites -> Sprites
loaded sheet texture sprites =
    case sheet of
        Hero ->
            { sprites | hero = texture }

        Aliens ->
            { sprites | aliens = texture }

        Street i ->
            { sprites | streets = Maybe.map (\t -> Dict.insert i t sprites.streets) texture |> Maybe.withDefault sprites.streets }

        Boss ->
            { sprites | boss = texture }

        Home ->
            { sprites | home = texture }

        Room ->
            { sprites | room = texture }

        EndingSheet ->
            { sprites | ending = texture }

        School ->
            { sprites | school = texture }


{-| The backdrop of stage i, counting from 0.
-}
street : Int -> Sprites -> Maybe Texture
street i sprites =
    Dict.get i sprites.streets
