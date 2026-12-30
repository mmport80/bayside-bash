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

-}

import Canvas.Texture as Texture exposing (Texture)


type alias Sprites =
    { hero : Maybe Texture
    , aliens : Maybe Texture
    , street : Maybe Texture
    , boss : Maybe Texture
    }


type Sheet
    = Hero
    | Aliens
    | Street
    | Boss


empty : Sprites
empty =
    { hero = Nothing, aliens = Nothing, street = Nothing, boss = Nothing }


sources : (Sheet -> Maybe Texture -> msg) -> List (Texture.Source msg)
sources toMsg =
    [ Texture.loadFromImageUrl "sprites/hero.png" (toMsg Hero)
    , Texture.loadFromImageUrl "sprites/aliens.png" (toMsg Aliens)
    , Texture.loadFromImageUrl "sprites/street.png" (toMsg Street)
    , Texture.loadFromImageUrl "sprites/boss.png" (toMsg Boss)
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
