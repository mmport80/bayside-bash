module Sim.Vec exposing
    ( Vec
    , add
    , angleDiff
    , angleOf
    , dist
    , fromAngle
    , len
    , scale
    , sub
    )

{-| Points and velocities in game pixels. Angles are in degrees, measured with y
pointing down: 0 is right, 90 is down, -90 is up.
-}


type alias Vec =
    { x : Float, y : Float }


add : Vec -> Vec -> Vec
add a b =
    { x = a.x + b.x, y = a.y + b.y }


sub : Vec -> Vec -> Vec
sub a b =
    { x = a.x - b.x, y = a.y - b.y }


scale : Float -> Vec -> Vec
scale k v =
    { x = k * v.x, y = k * v.y }


len : Vec -> Float
len v =
    sqrt (v.x * v.x + v.y * v.y)


dist : Vec -> Vec -> Float
dist a b =
    len (sub a b)


fromAngle : Float -> Float -> Vec
fromAngle deg length =
    { x = length * cos (degrees deg), y = length * sin (degrees deg) }


angleOf : Vec -> Float
angleOf v =
    atan2 v.y v.x * 180 / pi


{-| The signed turn from a to b, between -180 and 180.
-}
angleDiff : Float -> Float -> Float
angleDiff a b =
    let
        d =
            b - a

        wrapped =
            d - 360 * toFloat (floor ((d + 180) / 360))
    in
    wrapped
