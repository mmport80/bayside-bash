module Render.Sprites exposing (Sheet(..), Sprites, empty, loaded, sources)

{-| The generated sprite sheets in public/sprites (see art/gen/sprites.py). Until a
sheet has loaded, the scene draws plain shapes instead.

    hero.png     16 x 24 cells. Columns: down, down step, up, up step, left, left
                 step, right, right step. Rows: normal, white flash, goo 1 to 4,
                 then knocked out and cheer in row 6.
    aliens.png   24 x 24 cells. Rows: drone, walker, carrier (two frames, warning,
                 white), poof (four frames), items (bottle, bubble with J, J).
    street.png   the whole of stage 1, 192 px wide, top of the stage at the top.
    boss.png     64 x 32 cells: engine, carriage, carriage with its doors open;
                 the second row is the same in white.
    home.png     the ending: our parents' house at night, 192 x 400.
    room.png     the ending: the room with the cake, 192 x 400.
    ending.png   the family (16 x 24: dad, mum, C, A, each then cheering), cakes
                 (32 x 24 at y 24: lit, lit, blown out; the open door at x 96),
                 the mothership (96 x 40 at y 48, two frames) and the table front
                 (120 x 40 at y 88).

-}

import Canvas.Texture as Texture exposing (Texture)


type alias Sprites =
    { hero : Maybe Texture
    , aliens : Maybe Texture
    , street : Maybe Texture
    , boss : Maybe Texture
    , home : Maybe Texture
    , room : Maybe Texture
    , ending : Maybe Texture
    }


type Sheet
    = Hero
    | Aliens
    | Street
    | Boss
    | Home
    | Room
    | EndingSheet


empty : Sprites
empty =
    { hero = Nothing, aliens = Nothing, street = Nothing, boss = Nothing, home = Nothing, room = Nothing, ending = Nothing }


sources : (Sheet -> Maybe Texture -> msg) -> List (Texture.Source msg)
sources toMsg =
    [ Texture.loadFromImageUrl "sprites/hero.png" (toMsg Hero)
    , Texture.loadFromImageUrl "sprites/aliens.png" (toMsg Aliens)
    , Texture.loadFromImageUrl "sprites/street.png" (toMsg Street)
    , Texture.loadFromImageUrl "sprites/boss.png" (toMsg Boss)
    , Texture.loadFromImageUrl "sprites/home.png" (toMsg Home)
    , Texture.loadFromImageUrl "sprites/room.png" (toMsg Room)
    , Texture.loadFromImageUrl "sprites/ending.png" (toMsg EndingSheet)
    ]


loaded : Sheet -> Maybe Texture -> Sprites -> Sprites
loaded sheet texture sprites =
    case sheet of
        Hero ->
            { sprites | hero = texture }

        Aliens ->
            { sprites | aliens = texture }

        Street ->
            { sprites | street = texture }

        Boss ->
            { sprites | boss = texture }

        Home ->
            { sprites | home = texture }

        Room ->
            { sprites | room = texture }

        EndingSheet ->
            { sprites | ending = texture }
